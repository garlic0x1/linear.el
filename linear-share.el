;;; linear-share.el --- Share & agent-context export for linear.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: linear.el contributors
;; Keywords: tools

;;; Commentary:

;; Provides `linear-share-transient' for sharing Linear issues:
;; - Copy issue link (URL), Markdown link, or identifier
;; - Copy full structured Markdown context for pasting into an AI agent
;;   (automatically fetches full issue details when invoked from the list view)
;;
;; Supports both single issues and Dired-marked bulk selections.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'linear-api)
(require 'linear-cache)
(require 'linear-list)
(require 'linear-issue)
(require 'linear-transient)

(defcustom linear-share-include-comments t
  "When non-nil, include issue comments in copied agent context by default."
  :type 'boolean
  :group 'linear)

(defcustom linear-share-agent-context-function #'linear-share-format-agent-context
  "Function used to format a single issue alist for agent context export.
Called as (FUNC ISSUE INCLUDE-COMMENTS) and must return a string."
  :type 'function
  :group 'linear)

;;; Formatting

(defun linear-share-format-agent-context (issue &optional include-comments)
  "Format ISSUE alist as structured Markdown suitable for pasting to an agent.
When INCLUDE-COMMENTS is non-nil, include the chronological comments thread."
  (let* ((ident (or (alist-get 'identifier issue) ""))
         (title (or (alist-get 'title issue) ""))
         (url (alist-get 'url issue))
         (state (alist-get 'name (alist-get 'state issue)))
         (pri (linear-list-priority-name (alist-get 'priority issue)))
         (asgn (alist-get 'assignee issue))
         (asgn-str (if asgn
                       (or (alist-get 'name asgn)
                           (alist-get 'displayName asgn))
                     "Unassigned"))
         (proj (alist-get 'name (alist-get 'project issue)))
         (team (alist-get 'name (alist-get 'team issue)))
         (labels (alist-get 'nodes (alist-get 'labels issue)))
         (lbl-str (when labels
                    (mapconcat (lambda (l) (alist-get 'name l)) labels ", ")))
         (parent (alist-get 'parent issue))
         (children (alist-get 'nodes (alist-get 'children issue)))
         (rels (linear-issue--collect-relations issue))
         (desc (alist-get 'description issue))
         (comments (alist-get 'nodes (alist-get 'comments issue)))
         (lines nil))
    (push (format "# %s: %s" ident title) lines)
    (push "" lines)
    (when url (push (format "- **URL:** %s" url) lines))
    (when state (push (format "- **State:** %s" state) lines))
    (push (format "- **Priority:** %s" pri) lines)
    (push (format "- **Assignee:** %s" asgn-str) lines)
    (when proj (push (format "- **Project:** %s" proj) lines))
    (when team (push (format "- **Team:** %s" team) lines))
    (when lbl-str (push (format "- **Labels:** %s" lbl-str) lines))
    (when parent
      (push (format "- **Parent:** %s (%s)"
                    (or (alist-get 'identifier parent) "")
                    (or (alist-get 'title parent) ""))
            lines))
    (when children
      (push "- **Sub-issues:**" lines)
      (dolist (ch children)
        (let ((st (alist-get 'name (alist-get 'state ch))))
          (push (format "  - %s%s %s"
                        (or (alist-get 'identifier ch) "")
                        (if st (format " [%s]" st) "")
                        (or (alist-get 'title ch) ""))
                lines))))
    (when rels
      (push "- **Relations:**" lines)
      (dolist (rel rels)
        (let ((tgt (plist-get rel :target)))
          (push (format "  - %s: %s (%s)"
                        (plist-get rel :label)
                        (or (alist-get 'identifier tgt) "")
                        (or (alist-get 'title tgt) ""))
                lines))))
    (when (and desc (not (string-empty-p (string-trim desc))))
      (push "" lines)
      (push "## Description" lines)
      (push "" lines)
      (push (string-trim-right desc) lines))
    (when (and include-comments comments)
      (let ((sorted (sort (copy-sequence comments)
                          (lambda (a b)
                            (string< (or (alist-get 'createdAt a) "")
                                     (or (alist-get 'createdAt b) ""))))))
        (push "" lines)
        (push "## Comments" lines)
        (dolist (c sorted)
          (let* ((u (alist-get 'user c))
                 (uname (or (alist-get 'name u)
                            (alist-get 'displayName u)
                            "Unknown"))
                 (ts (linear-issue--format-timestamp (alist-get 'createdAt c)))
                 (body (string-trim-right (or (alist-get 'body c) ""))))
            (push "" lines)
            (push (format "### @%s (%s)" uname ts) lines)
            (push body lines)))))
    (string-join (nreverse lines) "\n")))

(defun linear-share--copy-string (text description)
  "Copy TEXT to the kill ring / system clipboard and report DESCRIPTION."
  (kill-new text)
  (message "Copied %s" description))

(defun linear-share--ensure-full-issues (issues callback)
  "Ensure every issue in ISSUES has full detail loaded, then call CALLBACK.
CALLBACK receives the list of full issue alists in the original order."
  (let* ((count (length issues))
         (results (make-vector count nil))
         (remaining 0))
    (cl-loop for issue in issues
             for idx from 0
             do (if (assq 'comments issue)
                    (aset results idx issue)
                  (cl-incf remaining)))
    (if (zerop remaining)
        (funcall callback (append results nil))
      (cl-loop for issue in issues
               for idx from 0
               unless (aref results idx)
               do (let ((slot idx)
                        (fallback issue)
                        (id (alist-get 'id issue)))
                    (linear-api-fetch-issue
                     id
                     (lambda (full)
                       (let ((resolved (or full fallback)))
                         (when full (linear-cache-put-issue full))
                         (aset results slot resolved)
                         (cl-decf remaining)
                         (when (zerop remaining)
                           (funcall callback (append results nil)))))
                     (lambda (err)
                       (message "Failed fetching detail for %s (%s); using summary"
                                (alist-get 'identifier fallback) err)
                       (aset results slot fallback)
                       (cl-decf remaining)
                       (when (zerop remaining)
                         (funcall callback (append results nil))))))))))

;;; Interactive Share Actions

;;;###autoload
(defun linear-share-copy-link ()
  "Copy the Linear URL(s) of target issue(s) to the clipboard."
  (interactive)
  (let* ((targets (linear-transient--require-targets))
         (urls (delq nil (mapcar (lambda (i) (alist-get 'url i)) targets))))
    (unless urls
      (user-error "Selected issue(s) have no URL"))
    (linear-share--copy-string
     (string-join urls "\n")
     (if (= (length urls) 1)
         (format "link: %s" (car urls))
       (format "%d issue links" (length urls))))))

;;;###autoload
(defun linear-share-copy-markdown-link ()
  "Copy Markdown link(s) `[ID: Title](URL)' for target issue(s)."
  (interactive)
  (let* ((targets (linear-transient--require-targets))
         (links (mapcar (lambda (i)
                          (format "[%s: %s](%s)"
                                  (or (alist-get 'identifier i) "")
                                  (or (alist-get 'title i) "")
                                  (or (alist-get 'url i) "")))
                        targets)))
    (linear-share--copy-string
     (string-join links "\n")
     (if (= (length links) 1)
         (format "Markdown link for %s" (alist-get 'identifier (car targets)))
       (format "%d Markdown links" (length links))))))

;;;###autoload
(defun linear-share-copy-identifier ()
  "Copy identifier(s) (e.g. ENG-123) for target issue(s)."
  (interactive)
  (let* ((targets (linear-transient--require-targets))
         (idents (delq nil (mapcar (lambda (i) (alist-get 'identifier i)) targets))))
    (linear-share--copy-string
     (string-join idents ", ")
     (format "identifier%s: %s"
             (if (= (length idents) 1) "" "s")
             (string-join idents ", ")))))

;;;###autoload
(defun linear-share-copy-agent-context (&optional args)
  "Copy rich Markdown context for target issue(s) to paste into an AI agent.
Respects `--no-comments' in transient ARGS."
  (interactive (list (and (bound-and-true-p transient-current-command)
                          (transient-args 'linear-share-transient))))
  (let* ((targets (linear-transient--require-targets))
         (no-comments (member "--no-comments" args))
         (include-comments (and linear-share-include-comments (not no-comments))))
    (linear-share--ensure-full-issues
     targets
     (lambda (full-issues)
       (let* ((chunks (mapcar (lambda (i)
                                (funcall linear-share-agent-context-function
                                         i include-comments))
                              full-issues))
              (text (string-join chunks "\n\n---\n\n"))
              (label (if (= (length full-issues) 1)
                         (format "agent context for %s (%d chars)"
                                 (alist-get 'identifier (car full-issues))
                                 (length text))
                       (format "agent context for %d issues (%d chars)"
                               (length full-issues)
                               (length text)))))
         (linear-share--copy-string text label))))))

;;; Transient Prefix

;;;###autoload
(transient-define-prefix linear-share-transient ()
  "Share Linear issue(s): copy link or agent-ready context."
  [:description
   (lambda () (format "Share: %s" (linear-transient--target-description)))
   ["Options"
    ("-C" "Exclude comments from agent context" "--no-comments")]
   ["Copy to clipboard"
    ("l" "Link (URL)" linear-share-copy-link)
    ("m" "Markdown link ([ID: Title](url))" linear-share-copy-markdown-link)
    ("i" "Identifier (e.g. ENG-123)" linear-share-copy-identifier)
    ("c" "Context for agent (Markdown)" linear-share-copy-agent-context)]])

(provide 'linear-share)
;;; linear-share.el ends here
