;;; linear-list.el --- Collapsible Dired-like issue list for linear.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: linear.el contributors
;; Keywords: tools, outlines

;;; Commentary:

;; Provides `linear-list-mode', a collapsible status-grouped issue list buffer
;; with Dired-style marking (`m', `u', `U', `t', `d', `x'), filtering, sorting,
;; and Magit-style section folding.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'linear-api)
(require 'linear-cache)

;; Forward declarations for cross-module interactive commands
(declare-function linear-issue-open "linear-issue" (id-or-identifier &optional list-buffer))
(declare-function linear-dispatch "linear-transient" ())
(declare-function linear-create-transient "linear-transient" ())
(declare-function linear-edit-transient "linear-transient" ())
(declare-function linear-link-transient "linear-transient" ())
(declare-function linear-filter-transient "linear-transient" ())
(declare-function linear-sort-transient "linear-transient" ())
(declare-function linear-set-state "linear-transient" ())
(declare-function linear-share-transient "linear-share" ())
(declare-function linear-set-project "linear" ())

;;; Faces

(defface linear-section-heading
  '((t :inherit bold :height 1.05))
  "Face for status group section headers."
  :group 'linear)

(defface linear-section-count
  '((t :inherit shadow))
  "Face for issue counts next to section headers."
  :group 'linear)

(defface linear-banner
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for the project/scope banner at the top of the list buffer."
  :group 'linear)

(defface linear-issue-id
  '((t :inherit font-lock-constant-face :weight semi-bold))
  "Face for issue identifiers like ENG-123."
  :group 'linear)

(defface linear-priority-urgent
  '((t :inherit error :weight bold))
  "Face for Urgent priority."
  :group 'linear)

(defface linear-priority-high
  '((t :inherit warning :weight semi-bold))
  "Face for High priority."
  :group 'linear)

(defface linear-priority-medium
  '((t :inherit default))
  "Face for Medium priority."
  :group 'linear)

(defface linear-priority-low
  '((t :inherit shadow))
  "Face for Low priority."
  :group 'linear)

(defface linear-priority-none
  '((t :inherit shadow))
  "Face for No priority."
  :group 'linear)

(defface linear-assignee
  '((t :inherit font-lock-variable-name-face))
  "Face for issue assignees."
  :group 'linear)

(defface linear-label
  '((t :inherit font-lock-string-face))
  "Face for issue labels."
  :group 'linear)

(defface linear-mark
  '((t :inherit warning :weight bold))
  "Face for Dired-style mark indicator (`*')."
  :group 'linear)

(defface linear-flag-delete
  '((t :inherit error :weight bold))
  "Face for Dired-style soft-delete flag (`D')."
  :group 'linear)

;;; Customization

(defcustom linear-collapsed-state-types '("completed" "canceled")
  "Linear workflow state types collapsed by default in the issue list."
  :type '(repeat string)
  :group 'linear)

(defcustom linear-list-show-empty-groups nil
  "When non-nil, show status groups even when they have zero matching issues."
  :type 'boolean
  :group 'linear)

(defcustom linear-list-default-sort 'priority
  "Default sort order for issues within each status group."
  :type '(choice (const :tag "Priority" priority)
                 (const :tag "Recently updated" updated)
                 (const :tag "Recently created" created)
                 (const :tag "Identifier" identifier)
                 (const :tag "Title" title))
  :group 'linear)

;;; Buffer-Local State

(defvar-local linear-list--scope nil
  "Active scope plist for this list buffer.
Shape: (:type project|team :id ID :name NAME :team-ids IDS
:unassigned-only BOOL).")

(defvar-local linear-list--marks nil
  "Hash table mapping issue ID -> ?* (marked) or ?D (flagged for soft-delete).")

(defvar-local linear-list--collapsed nil
  "Hash table mapping section key string -> t (collapsed) or nil (expanded).")

(defvar-local linear-list--filter nil
  "Filter plist: (:query STR :assignee ID|me|unassigned :priority INT :label STR).")

(defvar-local linear-list--sort nil
  "Active sort symbol within each status group.")

(defvar-local linear-list--initialized-folds nil
  "Non-nil once initial default fold states have been applied.")

;;; Priority Helpers

(defun linear-list-priority-label (priority)
  "Return compact fixed-width priority tag for integer PRIORITY (0..4)."
  (pcase priority
    (1 (propertize "Urg " 'face 'linear-priority-urgent))
    (2 (propertize "High" 'face 'linear-priority-high))
    (3 (propertize "Med " 'face 'linear-priority-medium))
    (4 (propertize "Low " 'face 'linear-priority-low))
    (_ (propertize "—   " 'face 'linear-priority-none))))

(defun linear-list-priority-name (priority)
  "Return full human-readable priority name for integer PRIORITY."
  (pcase priority
    (1 "Urgent")
    (2 "High")
    (3 "Medium")
    (4 "Low")
    (_ "No priority")))

(defun linear-list--priority-sort-key (priority)
  "Return numeric sort rank for PRIORITY where Urgent=1..Low=4 and None=5."
  (if (and (integerp priority) (> priority 0)) priority 5))

;;; Filtering & Sorting

(defun linear-list--issue-matches-filter-p (issue filter)
  "Return non-nil if ISSUE satisfies FILTER plist."
  (let ((query (plist-get filter :query))
        (assignee (plist-get filter :assignee))
        (priority (plist-get filter :priority))
        (label (plist-get filter :label))
        (unassigned-proj (and linear-list--scope
                              (plist-get linear-list--scope :unassigned-only))))
    (and
     (if unassigned-proj
         (null (alist-get 'project issue))
       t)
     (if (and query (not (string-empty-p query)))
         (let* ((q (downcase query))
                (ident (downcase (or (alist-get 'identifier issue) "")))
                (title (downcase (or (alist-get 'title issue) "")))
                (asgn (downcase (or (alist-get 'displayName (alist-get 'assignee issue))
                                    (alist-get 'name (alist-get 'assignee issue))
                                    "")))
                (labels (mapconcat
                         (lambda (l) (downcase (or (alist-get 'name l) "")))
                         (alist-get 'nodes (alist-get 'labels issue))
                         " ")))
           (or (string-search q ident)
               (string-search q title)
               (string-search q asgn)
               (string-search q labels)))
       t)
     (pcase assignee
       ('nil t)
       ('unassigned (null (alist-get 'assignee issue)))
       ('me (let ((vid (alist-get 'id (linear-cache-viewer))))
              (and vid (equal (alist-get 'id (alist-get 'assignee issue)) vid))))
       (uid (equal (alist-get 'id (alist-get 'assignee issue)) uid)))
     (if (integerp priority)
         (eql (or (alist-get 'priority issue) 0) priority)
       t)
     (if (and label (not (string-empty-p label)))
         (seq-some (lambda (l) (equal (alist-get 'name l) label))
                   (alist-get 'nodes (alist-get 'labels issue)))
       t))))

(defun linear-list--sort-issues (issues sort-by)
  "Return sorted copy of ISSUES according to SORT-BY."
  (sort (copy-sequence issues)
        (lambda (a b)
          (pcase sort-by
            ('updated
             (string> (or (alist-get 'updatedAt a) "")
                      (or (alist-get 'updatedAt b) "")))
            ('created
             (string> (or (alist-get 'createdAt a) "")
                      (or (alist-get 'createdAt b) "")))
            ('identifier
             (let ((na (or (alist-get 'number a) 0))
                   (nb (or (alist-get 'number b) 0)))
               (if (equal (alist-get 'key (alist-get 'team a))
                          (alist-get 'key (alist-get 'team b)))
                   (< na nb)
                 (string< (or (alist-get 'identifier a) "")
                          (or (alist-get 'identifier b) "")))))
            ('title
             (string< (downcase (or (alist-get 'title a) ""))
                      (downcase (or (alist-get 'title b) ""))))
            (_ ;; 'priority
             (let ((pa (linear-list--priority-sort-key (alist-get 'priority a)))
                   (pb (linear-list--priority-sort-key (alist-get 'priority b))))
               (if (/= pa pb)
                   (< pa pb)
                 (string> (or (alist-get 'updatedAt a) "")
                          (or (alist-get 'updatedAt b) "")))))))))

(defun linear-list--group-issues (issues)
  "Group ISSUES by workflow state into an ordered list of group plists.
Each group plist has (:key NAME :type TYPE :position POS :issues LIST)."
  (let ((groups (make-hash-table :test #'equal)))
    ;; Optionally pre-seed known workflow states for this scope
    (when (and linear-list-show-empty-groups linear-list--scope)
      (dolist (st (linear-cache-all-states (plist-get linear-list--scope :team-ids)))
        (let ((name (or (alist-get 'name st) "Unknown")))
          (unless (gethash name groups)
            (puthash name (list :key name
                                :type (or (alist-get 'type st) "unstarted")
                                :position (or (alist-get 'position st) 0)
                                :issues nil)
                     groups)))))
    (dolist (issue issues)
      (let* ((st (alist-get 'state issue))
             (name (or (alist-get 'name st) "No State"))
             (type (or (alist-get 'type st) "unstarted"))
             (pos (or (alist-get 'position st) 0))
             (entry (gethash name groups)))
        (unless entry
          (setq entry (list :key name :type type :position pos :issues nil))
          (puthash name entry groups))
        (plist-put entry :issues (cons issue (plist-get entry :issues)))))
    (let ((result nil))
      (maphash (lambda (_k v)
                 (plist-put v :issues
                            (linear-list--sort-issues
                             (plist-get v :issues)
                             (or linear-list--sort linear-list-default-sort)))
                 (push v result))
               groups)
      (sort result
            (lambda (a b)
              (let ((ra (linear-cache-state-type-rank (plist-get a :type)))
                    (rb (linear-cache-state-type-rank (plist-get b :type))))
                (if (/= ra rb)
                    (< ra rb)
                  (let ((pa (plist-get a :position))
                        (pb (plist-get b :position)))
                    (if (/= pa pb)
                        (< pa pb)
                      (string< (plist-get a :key) (plist-get b :key)))))))))))

;;; Rendering

(defun linear-list--format-filter-summary ()
  "Format active filters as a concise display string."
  (let ((parts nil))
    (when-let* ((q (plist-get linear-list--filter :query)))
      (unless (string-empty-p q)
        (push (format "query:%s" q) parts)))
    (pcase (plist-get linear-list--filter :assignee)
      ('nil nil)
      ('me (push "assignee:@me" parts))
      ('unassigned (push "assignee:none" parts))
      (uid (let ((m (seq-find (lambda (u) (equal (alist-get 'id u) uid))
                              (linear-cache-all-members))))
             (push (format "assignee:%s"
                           (or (alist-get 'displayName m) (alist-get 'name m) uid))
                   parts))))
    (when-let* ((p (plist-get linear-list--filter :priority)))
      (push (format "pri:%s" (linear-list-priority-name p)) parts))
    (when-let* ((l (plist-get linear-list--filter :label)))
      (push (format "label:%s" l) parts))
    (if parts
        (string-join (nreverse parts) ", ")
      "none")))

(defun linear-list--format-mark (issue-id)
  "Return 2-char propertized mark prefix for ISSUE-ID."
  (pcase (and linear-list--marks (gethash issue-id linear-list--marks))
    (?* (propertize "* " 'face 'linear-mark))
    (?D (propertize "D " 'face 'linear-flag-delete))
    (_  "  ")))

(defun linear-list--format-assignee (issue)
  "Return fixed-width formatted assignee string for ISSUE."
  (let* ((asgn (alist-get 'assignee issue))
         (raw (if asgn
                  (concat "@" (or (alist-get 'displayName asgn)
                                  (alist-get 'name asgn)
                                  "?"))
                "—"))
         (padded (truncate-string-to-width raw 13 nil ?\s "…")))
    (propertize padded 'face (if asgn 'linear-assignee 'shadow))))

(defun linear-list--format-labels (issue)
  "Return fixed-width formatted labels string for ISSUE."
  (let* ((labels (alist-get 'nodes (alist-get 'labels issue)))
         (raw (if labels
                  (mapconcat (lambda (l) (alist-get 'name l)) labels ", ")
                ""))
         (padded (truncate-string-to-width raw 18 nil ?\s "…")))
    (propertize padded 'face 'linear-label)))

(defun linear-list--format-issue-line (issue id-width)
  "Format a single ISSUE row with identifier padded to ID-WIDTH."
  (let* ((id (alist-get 'id issue))
         (ident (or (alist-get 'identifier issue) ""))
         (ident-str (propertize (truncate-string-to-width ident id-width nil ?\s)
                                'face 'linear-issue-id))
         (pri-str (linear-list-priority-label (alist-get 'priority issue)))
         (asgn-str (linear-list--format-assignee issue))
         (lbl-str (linear-list--format-labels issue))
         (title (or (alist-get 'title issue) ""))
         (mark-str (linear-list--format-mark id)))
    (format "  %s%s  %s  %s  %s  %s"
            mark-str ident-str pri-str asgn-str lbl-str title)))

(defun linear-list--scope-title ()
  "Return display title string for `linear-list--scope'."
  (if (not linear-list--scope)
      "No project selected (press P to choose)"
    (pcase (plist-get linear-list--scope :type)
      ('project (format "Project: %s" (plist-get linear-list--scope :name)))
      ('team (format "Team: %s%s"
                     (plist-get linear-list--scope :name)
                     (if (plist-get linear-list--scope :unassigned-only)
                         " (no project)"
                       "")))
      (_ "Linear"))))

(defun linear-list--section-chevron (collapsed-p)
  "Return chevron string for COLLAPSED-P state."
  (if collapsed-p "▸" "▾"))

(defun linear-list--header-line-string ()
  "Compute header-line string showing scope, filter, sort, and loading status."
  (let ((loading (if (> linear-api--in-flight 0) " [Loading...]" "")))
    (format " %s  |  Filter: %s  |  Sort: %s%s"
            (propertize (linear-list--scope-title) 'face 'linear-banner)
            (linear-list--format-filter-summary)
            (or linear-list--sort linear-list-default-sort)
            (propertize loading 'face 'warning))))

(defun linear-list-render ()
  "Re-render the current `linear-list-mode' buffer from cached issues."
  (when (derived-mode-p 'linear-list-mode)
    (let ((saved-issue-id (linear-list-issue-id-at-point))
          (saved-section (get-text-property (point) 'linear-section-key))
          (saved-line (line-number-at-pos))
          (inhibit-read-only t))
      (unless linear-list--marks
        (setq linear-list--marks (make-hash-table :test #'equal)))
      (unless linear-list--collapsed
        (setq linear-list--collapsed (make-hash-table :test #'equal)))
      (setq header-line-format '(:eval (linear-list--header-line-string)))
      (remove-overlays (point-min) (point-max) 'linear-section t)
      (erase-buffer)
      (if (not linear-list--scope)
          (insert (propertize "\n  No scope selected. Press P to select a Linear project or team.\n"
                              'face 'shadow))
        (let* ((all-issues (linear-cache-scope-issues linear-list--scope))
               (filtered (seq-filter (lambda (i)
                                       (linear-list--issue-matches-filter-p
                                        i linear-list--filter))
                                     all-issues))
               (groups (linear-list--group-issues filtered))
               (id-width (max 8
                              (or (cl-loop for i in filtered
                                           maximize (length (or (alist-get 'identifier i) "")))
                                  0))))
          (if (null groups)
              (insert (propertize
                       (if (null all-issues)
                           "\n  No issues in this scope. Press `c' to create one or `r' to refresh.\n"
                         "\n  No issues match the active filter. Press `f' to adjust or clear filters.\n")
                       'face 'shadow))
            (dolist (grp groups)
              (let* ((key (plist-get grp :key))
                     (type (plist-get grp :type))
                     (items (plist-get grp :issues))
                     (count (length items)))
                ;; Apply default collapsed state only on first render
                (unless linear-list--initialized-folds
                  (when (member type linear-collapsed-state-types)
                    (puthash key t linear-list--collapsed)))
                (let* ((collapsed-p (gethash key linear-list--collapsed))
                       (hdr-start (point)))
                  (insert (propertize (linear-list--section-chevron collapsed-p)
                                      'face 'linear-section-heading
                                      'linear-chevron t)
                          " "
                          (propertize key 'face 'linear-section-heading)
                          " "
                          (propertize (format "(%d)" count) 'face 'linear-section-count))
                  (let ((hdr-end (point)))
                    (insert "\n")
                    (let ((body-start (point)))
                      (dolist (issue items)
                        (let ((row-start (point)))
                          (insert (linear-list--format-issue-line issue id-width) "\n")
                          (add-text-properties
                           row-start (point)
                           (list 'linear-issue-id (alist-get 'id issue)
                                 'linear-issue-identifier (alist-get 'identifier issue)
                                 'linear-section-key key))))
                      (let* ((body-end (point))
                             (ov (make-overlay hdr-end body-end nil t nil)))
                        (overlay-put ov 'linear-section t)
                        (overlay-put ov 'linear-section-key key)
                        (when collapsed-p
                          (overlay-put ov 'invisible 'linear-section))
                        (add-text-properties
                         hdr-start (1+ hdr-end)
                         (list 'linear-section-header t
                               'linear-section-key key
                               'linear-section-overlay ov))
                        (when (> body-end body-start)
                          (add-text-properties
                           body-start body-end
                           (list 'linear-section-overlay ov))))))
                  (insert "\n"))))
              (setq linear-list--initialized-folds t))))
      ;; Restore point
      (goto-char (point-min))
      (cond
       ((and saved-issue-id (linear-list--goto-issue saved-issue-id)) t)
       ((and saved-section (linear-list--goto-section saved-section)) t)
       (t (goto-char (point-min))
          (forward-line (max 0 (1- saved-line)))
          (when (invisible-p (point))
            (linear-list-previous-section)))))))

(defun linear-list--goto-issue (issue-id)
  "Move point to the line for ISSUE-ID.  Return non-nil if found."
  (let ((pos (point-min))
        (found nil))
    (while (and (not found) (< pos (point-max)))
      (if (equal (get-text-property pos 'linear-issue-id) issue-id)
          (setq found pos)
        (setq pos (or (next-single-property-change pos 'linear-issue-id)
                      (point-max)))))
    (when found
      (goto-char found)
      (beginning-of-line)
      t)))

(defun linear-list--goto-section (section-key)
  "Move point to the section header for SECTION-KEY.  Return non-nil if found."
  (let ((pos (point-min))
        (found nil))
    (while (and (not found) (< pos (point-max)))
      (if (and (get-text-property pos 'linear-section-header)
               (equal (get-text-property pos 'linear-section-key) section-key))
          (setq found pos)
        (setq pos (or (next-single-property-change pos 'linear-section-header)
                      (point-max)))))
    (when found
      (goto-char found)
      (beginning-of-line)
      t)))

;;; Point & Target Queries

(defun linear-list-issue-id-at-point ()
  "Return the Linear issue UUID on the current line, or nil."
  (get-text-property (line-beginning-position) 'linear-issue-id))

(defun linear-list-issue-at-point ()
  "Return the cached issue alist at point, or nil."
  (when-let* ((id (linear-list-issue-id-at-point)))
    (linear-cache-get-issue id)))

(defun linear-list-marked-issue-ids (&optional mark-char)
  "Return list of issue IDs marked with MARK-CHAR (default ?*) in display order."
  (let ((want (or mark-char ?*))
        (ids nil))
    (when linear-list--marks
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          (when-let* ((id (linear-list-issue-id-at-point)))
            (when (eql (gethash id linear-list--marks) want)
              (push id ids)))
          (forward-line 1))))
    (nreverse ids)))

(defun linear-list-marked-issues (&optional mark-char)
  "Return list of cached issue alists marked with MARK-CHAR (default ?*)."
  (delq nil (mapcar #'linear-cache-get-issue
                    (linear-list-marked-issue-ids mark-char))))

(defun linear-list-target-issues ()
  "Return marked issues if any are marked (`*'), else issue at point as a list."
  (or (linear-list-marked-issues ?*)
      (when-let* ((issue (linear-list-issue-at-point)))
        (list issue))))

;;; Section Folding & Navigation

(defun linear-list--set-section-collapsed (section-key collapsed-p)
  "Set fold state of SECTION-KEY to COLLAPSED-P and update its overlay/chevron."
  (unless linear-list--collapsed
    (setq linear-list--collapsed (make-hash-table :test #'equal)))
  (puthash section-key collapsed-p linear-list--collapsed)
  (save-excursion
    (when (linear-list--goto-section section-key)
      (let ((inhibit-read-only t)
            (ov (get-text-property (point) 'linear-section-overlay)))
        (when (overlayp ov)
          (overlay-put ov 'invisible (when collapsed-p 'linear-section)))
        (when (get-text-property (point) 'linear-chevron)
          (let ((props (text-properties-at (point))))
            (delete-char 1)
            (insert (apply #'propertize (linear-list--section-chevron collapsed-p)
                           props))))))))

(defun linear-list-toggle-section ()
  "Toggle folding of the status section at point."
  (interactive)
  (when-let* ((key (get-text-property (line-beginning-position) 'linear-section-key)))
    (let ((new-state (not (gethash key linear-list--collapsed))))
      (linear-list--set-section-collapsed key new-state)
      (when new-state
        (linear-list--goto-section key)))))

(defun linear-list-open-section ()
  "Expand the status section at point."
  (interactive)
  (when-let* ((key (get-text-property (line-beginning-position) 'linear-section-key)))
    (linear-list--set-section-collapsed key nil)))

(defun linear-list-close-section ()
  "Collapse the status section at point and move to its header."
  (interactive)
  (when-let* ((key (get-text-property (line-beginning-position) 'linear-section-key)))
    (linear-list--set-section-collapsed key t)
    (linear-list--goto-section key)))

(defun linear-list--all-section-keys ()
  "Return ordered list of all section keys present in the buffer."
  (let ((keys nil))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when (get-text-property (point) 'linear-section-header)
          (push (get-text-property (point) 'linear-section-key) keys))
        (forward-line 1)))
    (nreverse keys)))

(defun linear-list-expand-all-sections ()
  "Expand all status sections in the buffer."
  (interactive)
  (dolist (k (linear-list--all-section-keys))
    (linear-list--set-section-collapsed k nil)))

(defun linear-list-collapse-all-sections ()
  "Collapse all status sections in the buffer."
  (interactive)
  (dolist (k (linear-list--all-section-keys))
    (linear-list--set-section-collapsed k t))
  (when-let* ((key (get-text-property (line-beginning-position) 'linear-section-key)))
    (linear-list--goto-section key)))

(defun linear-list-toggle-all-sections ()
  "Toggle all sections: expand all if any are collapsed, else collapse all."
  (interactive)
  (let* ((keys (linear-list--all-section-keys))
         (any-collapsed (seq-some (lambda (k) (gethash k linear-list--collapsed)) keys)))
    (if any-collapsed
        (linear-list-expand-all-sections)
      (linear-list-collapse-all-sections))))

(defun linear-list-next-section ()
  "Move point to the next status section header."
  (interactive)
  (let ((start (point))
        (found nil))
    (save-excursion
      (forward-line 1)
      (while (and (not found) (not (eobp)))
        (if (get-text-property (point) 'linear-section-header)
            (setq found (point))
          (forward-line 1))))
    (if found
        (goto-char found)
      (goto-char start)
      (message "No next section"))))

(defun linear-list-previous-section ()
  "Move point to the previous status section header."
  (interactive)
  (let ((start (point))
        (found nil))
    (save-excursion
      (beginning-of-line)
      (while (and (not found) (not (bobp)))
        (forward-line -1)
        (when (get-text-property (point) 'linear-section-header)
          (setq found (point)))))
    (if found
        (goto-char found)
      (goto-char start)
      (message "No previous section"))))

;;; Dired-Style Marking

(defun linear-list--update-line-mark (issue-id)
  "Update the displayed 2-character mark cell on the current line for ISSUE-ID."
  (let ((inhibit-read-only t))
    (save-excursion
      (beginning-of-line)
      (when (equal (get-text-property (point) 'linear-issue-id) issue-id)
        (let ((props (text-properties-at (point))))
          (forward-char 2)
          (delete-char 2)
          (let ((start (point)))
            (insert (linear-list--format-mark issue-id))
            (add-text-properties start (point)
                                 (list 'linear-issue-id (plist-get props 'linear-issue-id)
                                       'linear-issue-identifier (plist-get props 'linear-issue-identifier)
                                       'linear-section-key (plist-get props 'linear-section-key)
                                       'linear-section-overlay (plist-get props 'linear-section-overlay)))))))))

(defun linear-list--apply-mark-to-id (issue-id mark-char)
  "Set or clear MARK-CHAR (nil clears) on ISSUE-ID."
  (unless linear-list--marks
    (setq linear-list--marks (make-hash-table :test #'equal)))
  (if mark-char
      (puthash issue-id mark-char linear-list--marks)
    (remhash issue-id linear-list--marks)))

(defun linear-list--section-issue-ids (section-key)
  "Return all issue IDs inside SECTION-KEY."
  (let ((ids nil))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when (and (equal (get-text-property (point) 'linear-section-key) section-key)
                   (get-text-property (point) 'linear-issue-id))
          (push (get-text-property (point) 'linear-issue-id) ids))
        (forward-line 1)))
    (nreverse ids)))

(defun linear-list--mark-region-or-line (mark-char &optional beg end)
  "Apply MARK-CHAR (nil clears) to region BEG..END, section, or current issue."
  (cond
   ((and beg end (/= beg end))
    (save-excursion
      (goto-char beg)
      (beginning-of-line)
      (let ((limit (save-excursion (goto-char end) (end-of-line) (point))))
        (while (and (<= (point) limit) (not (eobp)))
          (when-let* ((id (linear-list-issue-id-at-point)))
            (unless (invisible-p (point))
              (linear-list--apply-mark-to-id id mark-char)
              (linear-list--update-line-mark id)))
          (forward-line 1))))
    (deactivate-mark))
   ((get-text-property (line-beginning-position) 'linear-section-header)
    (let* ((key (get-text-property (line-beginning-position) 'linear-section-key))
           (ids (linear-list--section-issue-ids key)))
      (dolist (id ids)
        (linear-list--apply-mark-to-id id mark-char))
      (linear-list-render)))
   ((when-let* ((id (linear-list-issue-id-at-point)))
      (linear-list--apply-mark-to-id id mark-char)
      (linear-list--update-line-mark id)
      (forward-line 1)
      t))
   (t
    (forward-line 1))))

(defun linear-list-mark (&optional beg end)
  "Mark issue at point, section at point, or issues in active region."
  (interactive (when (use-region-p) (list (region-beginning) (region-end))))
  (linear-list--mark-region-or-line ?* beg end))

(defun linear-list-unmark (&optional beg end)
  "Unmark issue at point, section at point, or issues in active region."
  (interactive (when (use-region-p) (list (region-beginning) (region-end))))
  (linear-list--mark-region-or-line nil beg end))

(defun linear-list-flag-delete (&optional beg end)
  "Flag issue at point (or region/section) for soft-delete (archive)."
  (interactive (when (use-region-p) (list (region-beginning) (region-end))))
  (linear-list--mark-region-or-line ?D beg end))

(defun linear-list-unmark-all ()
  "Remove all marks and soft-delete flags."
  (interactive)
  (when linear-list--marks
    (clrhash linear-list--marks))
  (linear-list-render)
  (message "Cleared all marks"))

(defun linear-list-toggle-marks ()
  "Toggle `*` marks on all visible issues (leaving `D` flags intact)."
  (interactive)
  (unless linear-list--marks
    (setq linear-list--marks (make-hash-table :test #'equal)))
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (when-let* ((id (linear-list-issue-id-at-point)))
        (unless (invisible-p (point))
          (let ((cur (gethash id linear-list--marks)))
            (cond
             ((eql cur ?*) (remhash id linear-list--marks))
             ((eql cur ?D) nil)
             (t (puthash id ?* linear-list--marks))))))
      (forward-line 1)))
  (linear-list-render))

(defun linear-list-execute-flagged ()
  "Archive (soft-delete) all issues flagged with `D'."
  (interactive)
  (let ((flagged (linear-list-marked-issues ?D)))
    (unless flagged
      (user-error "No issues flagged for soft-delete (press `d' to flag)"))
    (let* ((idents (mapcar (lambda (i) (alist-get 'identifier i)) flagged))
           (prompt (format "Archive (soft-delete) %d issue%s (%s)? "
                           (length flagged)
                           (if (= (length flagged) 1) "" "s")
                           (string-join idents ", "))))
      (when (y-or-n-p prompt)
        (let ((remaining (length flagged))
              (succeeded 0)
              (buf (current-buffer)))
          (dolist (issue flagged)
            (let ((id (alist-get 'id issue)))
              (linear-api-archive-issue
               id
               (lambda (_archived-id)
                 (cl-incf succeeded)
                 (cl-decf remaining)
                 (linear-cache-remove-issue id)
                 (when (buffer-live-p buf)
                   (with-current-buffer buf
                     (when linear-list--marks
                       (remhash id linear-list--marks))
                     (when (zerop remaining)
                       (linear-list-render)
                       (message "Archived %d issue%s"
                                succeeded (if (= succeeded 1) "" "s"))))))
               (lambda (err)
                 (cl-decf remaining)
                 (message "Failed to archive %s: %s"
                          (alist-get 'identifier issue) err)
                 (when (and (zerop remaining) (buffer-live-p buf))
                   (with-current-buffer buf
                     (linear-list-render))))))))))))

;;; Actions & Refresh

(defun linear-list-open-at-point ()
  "Open the issue at point in `linear-issue-mode', or toggle section header."
  (interactive)
  (cond
   ((get-text-property (line-beginning-position) 'linear-section-header)
    (linear-list-toggle-section))
   ((when-let* ((id (linear-list-issue-id-at-point)))
      (linear-issue-open id (current-buffer))
      t))
   (t
    (user-error "No issue at point"))))

(defun linear-list-browse-at-point ()
  "Open the issue at point in the system web browser."
  (interactive)
  (if-let* ((issue (linear-list-issue-at-point))
            (url (alist-get 'url issue)))
      (browse-url url)
    (user-error "No issue URL at point")))

(defun linear-list-copy-identifier-or-url (&optional arg)
  "Copy identifier of issue at point to kill ring.
With prefix ARG, copy its URL instead."
  (interactive "P")
  (if-let* ((issue (linear-list-issue-at-point)))
      (let ((val (if arg
                     (alist-get 'url issue)
                   (alist-get 'identifier issue))))
        (kill-new val)
        (message "Copied: %s" val))
    (user-error "No issue at point")))

(defun linear-list-refresh (&optional force-bootstrap)
  "Refresh issues for the current scope from Linear.
With prefix argument FORCE-BOOTSTRAP, also refresh workspace metadata."
  (interactive "P")
  (unless linear-list--scope
    (user-error "No Linear scope active.  Press `P' to select a project"))
  (let ((buf (current-buffer))
        (scope linear-list--scope))
    (linear-cache-ensure-bootstrap
     (lambda ()
       (linear-cache-ensure-team-metadata
        (plist-get scope :team-ids)
        (lambda ()
          (when (buffer-live-p buf)
            (with-current-buffer buf
              (linear-list-render))))
        force-bootstrap)
       (let ((on-issues
              (lambda (issues)
                (linear-cache-put-scope-issues scope issues)
                (let ((issue-tids (delq nil (mapcar (lambda (i)
                                                      (alist-get 'id (alist-get 'team i)))
                                                    issues))))
                  (when issue-tids
                    (linear-cache-ensure-team-metadata issue-tids nil)))
                (when (buffer-live-p buf)
                  (with-current-buffer buf
                    (linear-list-render)
                    (message "Loaded %d issues for %s"
                             (length issues)
                             (plist-get scope :name)))))))
         (pcase (plist-get scope :type)
           ('project
            (linear-api-fetch-project-issues (plist-get scope :id) on-issues))
           ('team
            (linear-api-fetch-team-issues (plist-get scope :id) on-issues)))))
     force-bootstrap)))

(defun linear-list-refresh-all-buffers ()
  "Re-render all open `linear-list-mode' buffers from cache."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'linear-list-mode)
        (linear-list-render)))))

;;; Major Mode

(defvar linear-list-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'linear-list-open-at-point)
    (define-key map (kbd "TAB") #'linear-list-toggle-section)
    (define-key map (kbd "<backtab>") #'linear-list-toggle-all-sections)
    (define-key map (kbd "M-n") #'linear-list-next-section)
    (define-key map (kbd "M-p") #'linear-list-previous-section)
    (define-key map (kbd "m") #'linear-list-mark)
    (define-key map (kbd "u") #'linear-list-unmark)
    (define-key map (kbd "U") #'linear-list-unmark-all)
    (define-key map (kbd "t") #'linear-list-toggle-marks)
    (define-key map (kbd "d") #'linear-list-flag-delete)
    (define-key map (kbd "x") #'linear-list-execute-flagged)
    (define-key map (kbd "r") #'linear-list-refresh)
    (define-key map (kbd "o") #'linear-list-browse-at-point)
    (define-key map (kbd "w") #'linear-share-transient)
    (define-key map (kbd "P") #'linear-set-project)
    (define-key map (kbd "?") #'linear-dispatch)
    (define-key map (kbd "c") #'linear-create-transient)
    (define-key map (kbd "e") #'linear-edit-transient)
    (define-key map (kbd "s") #'linear-set-state)
    (define-key map (kbd "L") #'linear-link-transient)
    (define-key map (kbd "f") #'linear-filter-transient)
    (define-key map (kbd "S") #'linear-sort-transient)
    map)
  "Keymap for `linear-list-mode'.")

(define-derived-mode linear-list-mode special-mode "Linear-List"
  "Major mode for browsing Linear issues grouped by workflow status.

\\{linear-list-mode-map}"
  (setq truncate-lines t
        buffer-read-only t
        linear-list--marks (make-hash-table :test #'equal)
        linear-list--collapsed (make-hash-table :test #'equal)
        linear-list--sort linear-list-default-sort)
  (add-to-invisibility-spec '(linear-section . nil))
  (hl-line-mode 1))

(defun linear-list-buffer-name (scope)
  "Return buffer name for SCOPE."
  (format "*linear: %s*" (or (plist-get scope :name) "Issues")))

(defun linear-list-open-scope (scope &optional refresh)
  "Open or switch to the `linear-list-mode' buffer for SCOPE.
When REFRESH is non-nil (or cache is empty for SCOPE), fetch from Linear."
  (let* ((buf-name (linear-list-buffer-name scope))
         (buf (get-buffer-create buf-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'linear-list-mode)
        (linear-list-mode))
      (unless (equal (linear-cache-scope-key linear-list--scope)
                     (linear-cache-scope-key scope))
        (setq linear-list--scope scope
              linear-list--initialized-folds nil)
        (clrhash linear-list--marks)
        (clrhash linear-list--collapsed))
      (linear-list-render)
      (when (or refresh (null (linear-cache-scope-issues scope)))
        (linear-list-refresh)))
    (pop-to-buffer-same-window buf)
    buf))

(provide 'linear-list)
;;; linear-list.el ends here
