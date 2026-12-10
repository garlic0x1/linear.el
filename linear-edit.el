;;; linear-edit.el --- Commit-style edit buffers for linear.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: linear.el contributors
;; Keywords: tools

;;; Commentary:

;; Provides `linear-edit-mode', a minor mode for composing Linear issue
;; titles/descriptions and comments with `C-c C-c' (or Evil `ZZ') to submit
;; and `C-c C-k' (or Evil `ZQ') to cancel.

;;; Code:

(require 'subr-x)
(require 'linear-api)
(require 'linear-cache)
(require 'linear-list)
(require 'linear-issue)

(defcustom linear-edit-major-mode nil
  "Major mode to use for `linear-edit-mode' buffers.
When nil, prefers `gfm-mode', then `markdown-mode', else `text-mode'."
  :type '(choice (const :tag "Auto (gfm/markdown/text)" nil)
                 (function :tag "Major mode function"))
  :group 'linear)

(defvar-local linear-edit--on-commit nil
  "Function called with the buffer text string when user commits.")

(defvar-local linear-edit--prev-window-config nil
  "Window configuration saved before opening the edit buffer.")

(defvar linear-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'linear-edit-commit)
    (define-key map (kbd "C-c C-k") #'linear-edit-cancel)
    map)
  "Keymap for `linear-edit-mode'.")

(define-minor-mode linear-edit-mode
  "Minor mode for editing Linear issue content or comments.
Press \\[linear-edit-commit] to submit, \\[linear-edit-cancel] to cancel."
  :lighter " Linear-Edit"
  :keymap linear-edit-mode-map)

(defun linear-edit--choose-major-mode ()
  "Return the major mode function to activate in edit buffers."
  (cond
   ((and linear-edit-major-mode (fboundp linear-edit-major-mode))
    linear-edit-major-mode)
   ((fboundp 'gfm-mode) #'gfm-mode)
   ((fboundp 'markdown-mode) #'markdown-mode)
   (t #'text-mode)))

(defun linear-edit--close-buffer ()
  "Kill the current edit buffer and restore the previous window configuration."
  (let ((cfg linear-edit--prev-window-config)
        (buf (current-buffer)))
    (kill-buffer buf)
    (when (window-configuration-p cfg)
      (set-window-configuration cfg))))

(defun linear-edit-commit ()
  "Submit the contents of the current `linear-edit-mode' buffer to Linear."
  (interactive)
  (unless linear-edit--on-commit
    (user-error "No submit handler configured for this buffer"))
  (let ((content (buffer-substring-no-properties (point-min) (point-max)))
        (fn linear-edit--on-commit))
    (funcall fn content)
    (linear-edit--close-buffer)))

(defun linear-edit-cancel ()
  "Abort editing and discard the current `linear-edit-mode' buffer."
  (interactive)
  (when (or (not (buffer-modified-p))
            (y-or-n-p "Discard unsaved Linear edits? "))
    (linear-edit--close-buffer)
    (message "Linear edit cancelled")))

(defun linear-edit-parse-title-and-body (text)
  "Split TEXT into (TITLE . DESCRIPTION).
The first non-empty line is TITLE; everything after it (trimmed of leading
blank lines) is DESCRIPTION (or nil if empty)."
  (let* ((trimmed (string-trim-left text))
         (nl (string-search "\n" trimmed))
         (title (string-trim (if nl (substring trimmed 0 nl) trimmed)))
         (body (when nl
                 (let ((rest (string-trim (substring trimmed (1+ nl)))))
                   (unless (string-empty-p rest) rest)))))
    (cons title body)))

(defun linear-edit-open (buffer-name header initial-content on-commit)
  "Open a `linear-edit-mode' buffer named BUFFER-NAME.
HEADER is shown in `header-line-format'.  INITIAL-CONTENT pre-fills the
buffer.  ON-COMMIT is called with the final buffer string on submit."
  (let ((cfg (current-window-configuration))
        (buf (get-buffer-create buffer-name)))
    (with-current-buffer buf
      (erase-buffer)
      (funcall (linear-edit--choose-major-mode))
      (when initial-content
        (insert initial-content))
      (goto-char (point-min))
      (set-buffer-modified-p nil)
      (linear-edit-mode 1)
      (setq linear-edit--on-commit on-commit
            linear-edit--prev-window-config cfg
            header-line-format
            (format " %s  |  C-c C-c (ZZ): submit  |  C-c C-k (ZQ): cancel"
                    header)))
    (pop-to-buffer buf)
    buf))

;;; High-level Edit Workflows

(defun linear-edit-new-issue (base-input &optional scope initial-title)
  "Open an edit buffer to compose a new issue merged into BASE-INPUT hash-table.
SCOPE is the optional active scope to update in cache upon creation."
  (let ((team (linear-cache-find-team (gethash "teamId" base-input)))
        (proj (linear-cache-find-project (gethash "projectId" base-input))))
    (linear-edit-open
     "*linear-new-issue*"
     (format "New Issue (%s%s) — Line 1: Title, rest: Markdown description"
             (or (alist-get 'key team) "Team")
             (if proj (format " / %s" (alist-get 'name proj)) ""))
     (if (and initial-title (not (string-empty-p initial-title)))
         (concat initial-title "\n\n")
       "")
     (lambda (text)
       (pcase-let ((`(,title . ,desc) (linear-edit-parse-title-and-body text)))
         (when (string-empty-p title)
           (user-error "Issue title cannot be empty"))
         (puthash "title" title base-input)
         (when desc
           (puthash "description" desc base-input))
         (linear-api-create-issue
          base-input
          (lambda (issue)
            (if scope
                (linear-cache-add-issue-to-scope scope issue)
              (linear-cache-put-issue issue))
            (linear-list-refresh-all-buffers)
            (message "Created %s: %s"
                     (alist-get 'identifier issue)
                     (alist-get 'title issue)))))))))

(defun linear-edit-title-and-description (issue)
  "Open an edit buffer to edit ISSUE's title and description."
  (let* ((id (alist-get 'id issue))
         (ident (alist-get 'identifier issue))
         (title (or (alist-get 'title issue) ""))
         (desc (or (alist-get 'description issue) ""))
         (initial (if (string-empty-p desc)
                      (concat title "\n\n")
                    (concat title "\n\n" desc))))
    (linear-edit-open
     (format "*linear-edit: %s*" ident)
     (format "Edit %s — Line 1: Title, rest: Markdown description" ident)
     initial
     (lambda (text)
       (pcase-let ((`(,new-title . ,new-desc) (linear-edit-parse-title-and-body text)))
         (when (string-empty-p new-title)
           (user-error "Issue title cannot be empty"))
         (let ((input (linear-api--make-vars
                       "title" new-title
                       "description" (or new-desc ""))))
           (linear-api-update-issue
            id input
            (lambda (updated)
              (linear-cache-put-issue updated)
              (linear-list-refresh-all-buffers)
              (linear-issue-refresh-all-buffers)
              (message "Updated %s" ident)))))))))

(defun linear-edit-description (issue)
  "Open an edit buffer to edit only ISSUE's Markdown description."
  (let* ((id (alist-get 'id issue))
         (ident (alist-get 'identifier issue))
         (desc (or (alist-get 'description issue) "")))
    (linear-edit-open
     (format "*linear-desc: %s*" ident)
     (format "Description for %s" ident)
     desc
     (lambda (text)
       (let ((input (linear-api--make-vars "description" (string-trim-right text))))
         (linear-api-update-issue
          id input
          (lambda (updated)
            (linear-cache-put-issue updated)
            (linear-list-refresh-all-buffers)
            (linear-issue-refresh-all-buffers)
            (message "Updated description for %s" ident))))))))

(defun linear-edit-comment (issue)
  "Open an edit buffer to compose and submit a comment on ISSUE."
  (let* ((id (alist-get 'id issue))
         (ident (alist-get 'identifier issue)))
    (linear-edit-open
     (format "*linear-comment: %s*" ident)
     (format "Comment on %s" ident)
     ""
     (lambda (text)
       (let ((body (string-trim text)))
         (when (string-empty-p body)
           (user-error "Comment cannot be empty"))
         (linear-api-create-comment
          id body
          (lambda (_comment)
            (message "Posted comment on %s" ident)
            (dolist (buf (buffer-list))
              (with-current-buffer buf
                (when (and (derived-mode-p 'linear-issue-mode)
                           (equal linear-issue--id id))
                  (linear-issue-refresh)))))))))))

(provide 'linear-edit)
;;; linear-edit.el ends here
