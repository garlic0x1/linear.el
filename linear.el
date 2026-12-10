;;; linear.el --- Magit-style Transient client for Linear -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: linear.el contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, outlines
;; URL: https://github.com/garlic0x1/linear.el

;;; Commentary:

;; A Linear client for Emacs featuring:
;; - Collapsible, workflow-status-grouped Dired-like issue lists
;; - Magit-style Transient menus for CRUD, filtering, sorting, and linking
;; - Commit-style Markdown edit buffers (`C-c C-c' / `ZZ' and `C-c C-k' / `ZQ')
;; - First-class `evil' + `evil-collection' compatibility
;; - Soft-delete (archive) default for Dired flag-and-execute (`d' + `x')
;;
;; Quick start:
;;   (require 'linear)
;;   (setq linear-default-project "My Project") ; or set in .dir-locals.el
;;   M-x linear

;;; Code:

(require 'cl-lib)
(require 'linear-api)
(require 'linear-oauth)
(require 'linear-cache)
(require 'linear-list)
(require 'linear-issue)
(require 'linear-edit)
(require 'linear-transient)
(require 'linear-share)
(require 'linear-evil)

(defvar Info-additional-directory-list)
(defvar Info-directory-list)

(defconst linear--doc-dir
  (let* ((file (or load-file-name buffer-file-name (locate-library "linear")))
         (root (and file (file-name-directory file))))
    (and root (expand-file-name "doc" root)))
  "Directory containing the `linear.el' Info manual.")

(defun linear--register-info-dir ()
  "Register `linear--doc-dir' with Emacs Info so `C-h i' finds the manual."
  (when (and linear--doc-dir (file-directory-p linear--doc-dir))
    (unless (boundp 'Info-additional-directory-list)
      (setq Info-additional-directory-list nil))
    (add-to-list 'Info-additional-directory-list linear--doc-dir)
    (when (bound-and-true-p Info-directory-list)
      (add-to-list 'Info-directory-list linear--doc-dir))))

(linear--register-info-dir)
(with-eval-after-load 'info
  (linear--register-info-dir))

;;;###autoload
(defun linear-info ()
  "Open the `linear.el' Info manual."
  (interactive)
  (require 'info)
  (linear--register-info-dir)
  (info "(linear)"))

(defcustom linear-default-project nil
  "Default Linear project name, slug, or UUID to open with `linear'.
Safe as a directory-local variable (e.g. in `.dir-locals.el') so each
repository can automatically open its corresponding Linear project."
  :type '(choice (const :tag "Prompt on open" nil)
                 (string :tag "Project name, slug, or ID"))
  :safe #'stringp
  :group 'linear)

(defvar linear--active-scope nil
  "Last selected Linear scope plist across the session.")

(defun linear--make-project-scope (project)
  "Construct a scope plist from PROJECT alist."
  (let ((team-ids (mapcar (lambda (tm) (alist-get 'id tm))
                          (alist-get 'nodes (alist-get 'teams project)))))
    (list :type 'project
          :id (alist-get 'id project)
          :name (alist-get 'name project)
          :team-ids team-ids)))

(defun linear--make-team-scope (team &optional unassigned-only)
  "Construct a scope plist from TEAM alist.
When UNASSIGNED-ONLY is non-nil, restrict view to issues without a project."
  (list :type 'team
        :id (alist-get 'id team)
        :key (alist-get 'key team)
        :name (alist-get 'name team)
        :team-ids (list (alist-get 'id team))
        :unassigned-only unassigned-only))

(defun linear--prompt-scope ()
  "Interactively prompt the user to choose a Linear Project or Team scope."
  (let ((choices nil))
    ;; Projects first (primary focus)
    (dolist (proj (linear-cache-projects))
      (let* ((teams (alist-get 'nodes (alist-get 'teams proj)))
             (tkeys (mapconcat (lambda (tm) (alist-get 'key tm)) teams ","))
             (label (format "[Project] %s%s"
                            (alist-get 'name proj)
                            (if (string-empty-p tkeys) "" (format " (%s)" tkeys)))))
        (push (cons label (linear--make-project-scope proj)) choices)))
    ;; Teams & Team-unassigned-to-project scopes
    (dolist (tm (linear-cache-teams))
      (push (cons (format "[Team] %s (%s)"
                          (alist-get 'name tm)
                          (alist-get 'key tm))
                  (linear--make-team-scope tm nil))
            choices)
      (push (cons (format "[Team / No Project] %s (%s)"
                          (alist-get 'name tm)
                          (alist-get 'key tm))
                  (linear--make-team-scope tm t))
            choices))
    (setq choices (nreverse choices))
    (unless choices
      (user-error "No Linear projects or teams found in workspace"))
    (let ((sel (completing-read "Linear scope (project or team): " choices nil t)))
      (cdr (assoc sel choices)))))

;;;###autoload
(defun linear-set-project (&optional force-refresh)
  "Select and switch to a Linear project (or team) scope.
With prefix argument FORCE-REFRESH, reload projects and teams from Linear first."
  (interactive "P")
  (let ((in-list (derived-mode-p 'linear-list-mode))
        (list-buf (current-buffer)))
    (linear-cache-ensure-bootstrap
     (lambda ()
       (let ((scope (linear--prompt-scope)))
         (setq linear--active-scope scope)
         (if (and in-list (buffer-live-p list-buf))
             (with-current-buffer list-buf
               (setq linear-list--scope scope
                     linear-list--initialized-folds nil)
               (clrhash linear-list--marks)
               (clrhash linear-list--collapsed)
               (rename-buffer (linear-list-buffer-name scope) t)
               (linear-list-render)
               (linear-list-refresh))
           (linear-list-open-scope scope t))))
     force-refresh)))

;;;###autoload
(defun linear (&optional choose-scope)
  "Open the Linear issue list for the active or default project.
Resolves scope in order:
1. Directory-local or customized `linear-default-project'
2. Previously active scope (`linear--active-scope')
3. Interactive project/team prompt (`linear-set-project')

With prefix argument CHOOSE-SCOPE, always prompt for a project/team."
  (interactive "P")
  (let ((preferred linear-default-project))
    (linear-cache-ensure-bootstrap
     (lambda ()
       (let ((scope
              (cond
               (choose-scope (linear--prompt-scope))
               ((and preferred (linear-cache-find-project preferred))
                (linear--make-project-scope (linear-cache-find-project preferred)))
               ((and preferred (linear-cache-find-team preferred))
                (linear--make-team-scope (linear-cache-find-team preferred)))
               (linear--active-scope linear--active-scope)
               (t (linear--prompt-scope)))))
         (setq linear--active-scope scope)
         (linear-list-open-scope scope))))))

;;;###autoload
(defalias 'linear-open #'linear)

(provide 'linear)
;;; linear.el ends here
