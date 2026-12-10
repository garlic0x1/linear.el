;;; linear-issue.el --- Issue detail view for linear.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: linear.el contributors
;; Keywords: tools

;;; Commentary:

;; Provides `linear-issue-mode' for viewing a single Linear issue: metadata,
;; clickable parent/sub-issues/relations, Markdown description, and comments.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'linear-api)
(require 'linear-cache)
(require 'linear-list)

(declare-function linear-dispatch "linear-transient" ())
(declare-function linear-create-transient "linear-transient" ())
(declare-function linear-edit-transient "linear-transient" ())
(declare-function linear-link-transient "linear-transient" ())
(declare-function linear-set-state "linear-transient" ())
(declare-function linear-share-transient "linear-share" ())
(declare-function linear-edit-comment "linear-edit" (issue))
(declare-function linear-edit-description "linear-edit" (issue))

;;; Faces

(defface linear-issue-title
  '((t :inherit bold :height 1.2))
  "Face for the issue title in detail view."
  :group 'linear)

(defface linear-meta-key
  '((t :inherit font-lock-keyword-face :weight semi-bold))
  "Face for metadata field labels."
  :group 'linear)

(defface linear-relation-type
  '((t :inherit font-lock-type-face :weight semi-bold))
  "Face for relation type headings (Blocks, Blocked by, etc.)."
  :group 'linear)

(defface linear-comment-header
  '((t :inherit font-lock-doc-face :weight semi-bold))
  "Face for comment author and timestamp headers."
  :group 'linear)

(defface linear-divider
  '((t :inherit shadow))
  "Face for section dividers."
  :group 'linear)

;;; Buffer-Local State

(defvar-local linear-issue--id nil
  "UUID of the issue displayed in this buffer.")

(defvar-local linear-issue--list-buffer nil
  "Originating `linear-list-mode' buffer, if any.")

(defvar-local linear-issue--history nil
  "Stack of previously viewed issue IDs for back-navigation.")

;;; Helpers

(defun linear-issue-current ()
  "Return the cached issue alist for the current `linear-issue-mode' buffer."
  (and linear-issue--id (linear-cache-get-issue linear-issue--id)))

(defun linear-issue--format-timestamp (iso)
  "Format ISO-8601 timestamp string ISO into compact YYYY-MM-DD HH:MM."
  (if (and (stringp iso) (>= (length iso) 16))
      (concat (substring iso 0 10) " " (substring iso 11 16))
    (or iso "")))

(defun linear-issue--insert-meta (label value &optional props)
  "Insert a single metadata row with LABEL and VALUE."
  (when (and value (not (string-empty-p value)))
    (let ((start (point)))
      (insert (propertize (format "%-11s " (concat label ":")) 'face 'linear-meta-key)
              value "\n")
      (when props
        (add-text-properties start (point) props)))))

(defun linear-issue--insert-linked-issue (prefix target &optional relation-id)
  "Insert a clickable linked issue line with PREFIX and TARGET issue alist."
  (let* ((id (alist-get 'id target))
         (ident (or (alist-get 'identifier target) "?"))
         (title (or (alist-get 'title target) ""))
         (st-name (alist-get 'name (alist-get 'state target)))
         (start (point)))
    (insert "  "
            (if prefix (concat (propertize prefix 'face 'linear-relation-type) " ") "")
            (propertize ident 'face 'linear-issue-id)
            (if st-name
                (propertize (format " [%s]" st-name) 'face 'shadow)
              "")
            "  " title "\n")
    (add-text-properties
     start (point)
     (append (list 'linear-link-target-id id
                   'linear-link-target-identifier ident
                   'mouse-face 'highlight
                   'help-echo "RET: open linked issue")
             (when relation-id
               (list 'linear-relation-id relation-id))))))

(defun linear-issue--collect-relations (issue)
  "Collect bidirectional relations for ISSUE.
Returns a list of plists: (:label STR :target ISSUE-ALIST :relation-id ID)."
  (let ((acc nil))
    ;; Outgoing relations
    (dolist (rel (alist-get 'nodes (alist-get 'relations issue)))
      (let ((type (alist-get 'type rel))
            (target (alist-get 'relatedIssue rel))
            (rid (alist-get 'id rel)))
        (when target
          (push (list :label (pcase type
                               ("blocks" "Blocks")
                               ("duplicate" "Duplicate of")
                               ("related" "Relates to")
                               ("similar" "Similar to")
                               (_ (capitalize (or type "Related"))))
                      :target target
                      :relation-id rid)
                acc))))
    ;; Incoming (inverse) relations
    (dolist (rel (alist-get 'nodes (alist-get 'inverseRelations issue)))
      (let ((type (alist-get 'type rel))
            (source (alist-get 'issue rel))
            (rid (alist-get 'id rel)))
        (when source
          (push (list :label (pcase type
                               ("blocks" "Blocked by")
                               ("duplicate" "Duplicated by")
                               ("related" "Relates to")
                               ("similar" "Similar to")
                               (_ (capitalize (or type "Related"))))
                      :target source
                      :relation-id rid)
                acc))))
    (nreverse acc)))

(defun linear-issue--section-divider (title)
  "Insert a clean section header for TITLE."
  (insert "\n"
          (propertize title 'face 'linear-section-heading)
          "\n"
          (propertize (make-string 60 ?─) 'face 'linear-divider)
          "\n"))

;;; Rendering

(defun linear-issue-render ()
  "Render the current `linear-issue-mode' buffer from cache."
  (when (derived-mode-p 'linear-issue-mode)
    (let ((issue (linear-issue-current))
          (saved-line (line-number-at-pos))
          (inhibit-read-only t))
      (erase-buffer)
      (if (not issue)
          (insert (propertize "\n  Loading issue...\n" 'face 'shadow))
        (let* ((ident (or (alist-get 'identifier issue) ""))
               (title (or (alist-get 'title issue) ""))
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
               (cycle (alist-get 'cycle issue))
               (cycle-str (when cycle
                            (or (alist-get 'name cycle)
                                (when-let* ((n (alist-get 'number cycle)))
                                  (format "Cycle %s" n)))))
               (est (alist-get 'estimate issue))
               (due (alist-get 'dueDate issue))
               (url (alist-get 'url issue))
               (parent (alist-get 'parent issue))
               (children (alist-get 'nodes (alist-get 'children issue)))
               (rels (linear-issue--collect-relations issue))
               (desc (alist-get 'description issue))
               (comments (alist-get 'nodes (alist-get 'comments issue))))
          (setq header-line-format
                (format " %s — %s  (e:edit  s:state  L:link  Y:share  C:comment  d:archive  ?:help)"
                        (propertize ident 'face 'linear-issue-id)
                        (truncate-string-to-width title 50 nil nil "…")))
          ;; Title Banner
          (insert (propertize ident 'face 'linear-issue-id)
                  "  "
                  (propertize title 'face 'linear-issue-title)
                  "\n"
                  (propertize (make-string 60 ?═) 'face 'linear-divider)
                  "\n")
          ;; Metadata
          (linear-issue--insert-meta "State" (or state "Unknown"))
          (linear-issue--insert-meta "Priority" pri)
          (linear-issue--insert-meta "Assignee" asgn-str)
          (when proj (linear-issue--insert-meta "Project" proj))
          (when team (linear-issue--insert-meta "Team" team))
          (when lbl-str (linear-issue--insert-meta "Labels" lbl-str))
          (when cycle-str (linear-issue--insert-meta "Cycle" cycle-str))
          (when est (linear-issue--insert-meta "Estimate" (format "%s" est)))
          (when due (linear-issue--insert-meta "Due" due))
          (when url
            (linear-issue--insert-meta
             "URL"
             (propertize url 'face 'link)
             (list 'linear-url url 'mouse-face 'highlight)))
          ;; Relations & Hierarchy
          (when (or parent children rels)
            (linear-issue--section-divider "Relations")
            (when parent
              (linear-issue--insert-linked-issue "Parent:     " parent))
            (dolist (child children)
              (linear-issue--insert-linked-issue "Sub-issue:  " child))
            (dolist (rel rels)
              (linear-issue--insert-linked-issue
               (format "%-12s" (concat (plist-get rel :label) ":"))
               (plist-get rel :target)
               (plist-get rel :relation-id))))
          ;; Description
          (linear-issue--section-divider "Description")
          (if (and desc (not (string-empty-p (string-trim desc))))
              (insert (string-trim-right desc) "\n")
            (insert (propertize "(No description — press `e' then `d' to edit)\n"
                                'face 'shadow)))
          ;; Comments
          (linear-issue--section-divider
           (format "Comments (%d)" (length comments)))
          (if (null comments)
              (insert (propertize "(No comments — press `C' to add a comment)\n"
                                  'face 'shadow))
            (let ((sorted (sort (copy-sequence comments)
                                (lambda (a b)
                                  (string< (or (alist-get 'createdAt a) "")
                                           (or (alist-get 'createdAt b) ""))))))
              (dolist (c sorted)
                (let* ((u (alist-get 'user c))
                       (uname (or (alist-get 'name u)
                                  (alist-get 'displayName u)
                                  "Unknown"))
                       (ts (linear-issue--format-timestamp (alist-get 'createdAt c)))
                       (body (or (alist-get 'body c) "")))
                  (insert (propertize (format "@%s · %s" uname ts)
                                      'face 'linear-comment-header)
                          "\n"
                          (string-trim-right body)
                          "\n\n")))))))
      (goto-char (point-min))
      (forward-line (max 0 (1- saved-line))))))

;;; Commands

(defun linear-issue-refresh ()
  "Fetch the latest detail for the current issue from Linear."
  (interactive)
  (unless linear-issue--id
    (user-error "No issue associated with this buffer"))
  (let ((buf (current-buffer))
        (id linear-issue--id))
    (linear-api-fetch-issue
     id
     (lambda (issue)
       (when issue
         (linear-cache-put-issue issue)
         (when (buffer-live-p buf)
           (with-current-buffer buf
             (setq linear-issue--id (alist-get 'id issue))
             (linear-issue-render)))
         (linear-list-refresh-all-buffers))))))

(defun linear-issue-follow-at-point ()
  "Jump to the linked issue or URL on the current line."
  (interactive)
  (cond
   ((when-let* ((target-id (get-text-property (point) 'linear-link-target-id)))
      (let ((prev-id linear-issue--id)
            (list-buf linear-issue--list-buffer))
        (when prev-id
          (push prev-id linear-issue--history))
        (setq linear-issue--id target-id
              linear-issue--list-buffer list-buf)
        (linear-issue-render)
        (linear-issue-refresh))
      t))
   ((when-let* ((url (get-text-property (point) 'linear-url)))
      (browse-url url)
      t))
   (t
    (user-error "No linked issue or URL at point"))))

(defun linear-issue-back ()
  "Navigate back to the previous issue in history, or return to the list buffer."
  (interactive)
  (cond
   (linear-issue--history
    (let ((prev (pop linear-issue--history)))
      (setq linear-issue--id prev)
      (linear-issue-render)
      (linear-issue-refresh)))
   ((buffer-live-p linear-issue--list-buffer)
    (pop-to-buffer-same-window linear-issue--list-buffer))
   (t
    (quit-window))))

(defun linear-issue-browse ()
  "Open the current issue in the web browser."
  (interactive)
  (if-let* ((issue (linear-issue-current))
            (url (alist-get 'url issue)))
      (browse-url url)
    (user-error "Issue has no URL")))

(defun linear-issue-copy-identifier-or-url (&optional arg)
  "Copy current issue's identifier (or URL with prefix ARG)."
  (interactive "P")
  (if-let* ((issue (linear-issue-current)))
      (let ((val (if arg
                     (alist-get 'url issue)
                   (alist-get 'identifier issue))))
        (kill-new val)
        (message "Copied: %s" val))
    (user-error "No issue loaded")))

(defun linear-issue-add-comment ()
  "Open an edit buffer to post a comment on the current issue."
  (interactive)
  (if-let* ((issue (linear-issue-current)))
      (linear-edit-comment issue)
    (user-error "No issue loaded")))

(defun linear-issue-archive ()
  "Archive (soft-delete) the current issue after confirmation."
  (interactive)
  (if-let* ((issue (linear-issue-current))
            (id (alist-get 'id issue))
            (ident (alist-get 'identifier issue)))
      (when (y-or-n-p (format "Archive (soft-delete) %s (%s)? "
                              ident (alist-get 'title issue)))
        (let ((buf (current-buffer))
              (list-buf linear-issue--list-buffer))
          (linear-api-archive-issue
           id
           (lambda (_archived-id)
             (linear-cache-remove-issue id)
             (linear-list-refresh-all-buffers)
             (message "Archived %s" ident)
             (when (buffer-live-p buf)
               (kill-buffer buf))
             (when (buffer-live-p list-buf)
               (pop-to-buffer-same-window list-buf))))))
    (user-error "No issue loaded")))

(defun linear-issue-unlink-at-point ()
  "Remove the issue relation on the current line, if any."
  (interactive)
  (if-let* ((rel-id (get-text-property (point) 'linear-relation-id))
            (target-ident (get-text-property (point) 'linear-link-target-identifier)))
      (when (y-or-n-p (format "Remove relation with %s? " target-ident))
        (let ((buf (current-buffer)))
          (linear-api-delete-relation
           rel-id
           (lambda (_deleted)
             (message "Removed relation with %s" target-ident)
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (linear-issue-refresh)))))))
    (user-error "No removable relation at point (use `L' for full link menu)")))

(defun linear-issue-refresh-all-buffers ()
  "Re-render all open `linear-issue-mode' buffers from cache."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'linear-issue-mode)
        (linear-issue-render)))))

;;; Major Mode & Entry Point

(defvar linear-issue-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'linear-issue-follow-at-point)
    (define-key map (kbd "^") #'linear-issue-back)
    (define-key map (kbd "r") #'linear-issue-refresh)
    (define-key map (kbd "o") #'linear-issue-browse)
    (define-key map (kbd "w") #'linear-share-transient)
    (define-key map (kbd "e") #'linear-edit-transient)
    (define-key map (kbd "s") #'linear-set-state)
    (define-key map (kbd "L") #'linear-link-transient)
    (define-key map (kbd "C") #'linear-issue-add-comment)
    (define-key map (kbd "c") #'linear-create-transient)
    (define-key map (kbd "d") #'linear-issue-archive)
    (define-key map (kbd "u") #'linear-issue-unlink-at-point)
    (define-key map (kbd "?") #'linear-dispatch)
    map)
  "Keymap for `linear-issue-mode'.")

(define-derived-mode linear-issue-mode special-mode "Linear-Issue"
  "Major mode for viewing a Linear issue.

\\{linear-issue-mode-map}"
  (setq buffer-read-only t
        truncate-lines nil)
  (visual-line-mode 1))

(defun linear-issue-open (id-or-identifier &optional list-buffer)
  "Open `linear-issue-mode' buffer for ID-OR-IDENTIFIER."
  (interactive "sLinear issue ID (e.g. ENG-123): ")
  (let* ((cached (linear-cache-get-issue id-or-identifier))
         (resolved-id (or (alist-get 'id cached) id-or-identifier))
         (buf (get-buffer-create "*linear-issue*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'linear-issue-mode)
        (linear-issue-mode))
      (when (and linear-issue--id (not (equal linear-issue--id resolved-id)))
        (push linear-issue--id linear-issue--history))
      (setq linear-issue--id resolved-id)
      (when list-buffer
        (setq linear-issue--list-buffer list-buffer))
      (linear-issue-render)
      (linear-issue-refresh))
    (pop-to-buffer buf)
    buf))

(provide 'linear-issue)
;;; linear-issue.el ends here
