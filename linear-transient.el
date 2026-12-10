;;; linear-transient.el --- Magit-style Transient UI for linear.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: linear.el contributors
;; Keywords: tools

;;; Commentary:

;; Magit-style `transient' menus for `linear.el':
;; - `linear-dispatch'        — Top-level hub
;; - `linear-create-transient'— Create issues with infix options + edit buffer / quick create
;; - `linear-edit-transient'  — Single & bulk field updates, prose editing, archive/delete
;; - `linear-link-transient'  — Link/unlink issues (blocks, blocked-by, relates, duplicate, parent)
;; - `linear-filter-transient'— Filter the issue list buffer
;; - `linear-sort-transient'  — Sort issues within status groups

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'transient)
(require 'linear-api)
(require 'linear-cache)
(require 'linear-list)
(require 'linear-issue)
(require 'linear-edit)

(declare-function linear-set-project "linear" ())
(declare-function linear-open "linear" ())
(declare-function linear-info "linear" ())
(declare-function linear-auth-transient "linear-oauth" ())
(declare-function linear-share-transient "linear-share" ())

;;; Context & Completion Helpers

(defun linear-transient--context-scope ()
  "Return the active Linear scope plist from the current or list buffer."
  (cond
   ((derived-mode-p 'linear-list-mode) linear-list--scope)
   ((and (derived-mode-p 'linear-issue-mode)
         (buffer-live-p linear-issue--list-buffer))
    (with-current-buffer linear-issue--list-buffer
      linear-list--scope))
   (t
    (cl-loop for buf in (buffer-list)
             when (with-current-buffer buf
                    (and (derived-mode-p 'linear-list-mode) linear-list--scope))
             return (with-current-buffer buf linear-list--scope)))))

(defun linear-transient--target-issues ()
  "Return target issue alists for the current buffer context.
In `linear-list-mode', returns marked issues if any, else issue at point.
In `linear-issue-mode', returns the current issue as a 1-element list."
  (cond
   ((derived-mode-p 'linear-list-mode)
    (linear-list-target-issues))
   ((derived-mode-p 'linear-issue-mode)
    (when-let* ((issue (linear-issue-current)))
      (list issue)))
   (t nil)))

(defun linear-transient--require-targets ()
  "Return target issues or signal `user-error'."
  (or (linear-transient--target-issues)
      (user-error "No Linear issue selected")))

(defun linear-transient--require-single-target ()
  "Return a single target issue or signal `user-error'."
  (let ((targets (linear-transient--require-targets)))
    (when (> (length targets) 1)
      (user-error "This action only supports a single issue (%d marked)"
                  (length targets)))
    (car targets)))

(defun linear-transient--default-team-id (&optional issues)
  "Infer the most relevant team ID from ISSUES or active scope."
  (or (when-let* ((first (car issues)))
        (alist-get 'id (alist-get 'team first)))
      (when-let* ((scope (linear-transient--context-scope)))
        (pcase (plist-get scope :type)
          ('team (plist-get scope :id))
          ('project (car (plist-get scope :team-ids)))))
      (alist-get 'id (car (linear-cache-teams)))))

(defun linear-transient--default-project-id ()
  "Infer the active project ID if current scope is a project."
  (when-let* ((scope (linear-transient--context-scope)))
    (when (eq (plist-get scope :type) 'project)
      (plist-get scope :id))))

(defun linear-transient--target-description ()
  "Format a concise description of target issue(s) for transient headers."
  (let ((targets (linear-transient--target-issues)))
    (cond
     ((null targets) "No issue selected")
     ((= (length targets) 1)
      (format "%s — %s"
              (alist-get 'identifier (car targets))
              (truncate-string-to-width (or (alist-get 'title (car targets)) "")
                                        48 nil nil "…")))
     (t
      (format "%d marked issues (%s)"
              (length targets)
              (truncate-string-to-width
               (mapconcat (lambda (i) (alist-get 'identifier i)) targets ", ")
               44 nil nil "…"))))))

;;; Completion Pickers

(defun linear-transient--pick-state (team-id &optional prompt)
  "Prompt for a workflow state in TEAM-ID and return the state alist."
  (let* ((states (or (and team-id (linear-cache-team-states team-id))
                     (linear-cache-all-states)))
         (choices (mapcar (lambda (st)
                            (cons (format "%s [%s]"
                                          (alist-get 'name st)
                                          (alist-get 'type st))
                                  st))
                          states))
         (sel (completing-read (or prompt "State: ") choices nil t)))
    (cdr (assoc sel choices))))

(defun linear-transient--pick-priority (&optional prompt)
  "Prompt for a Linear priority and return its integer (0..4)."
  (let* ((choices '(("1 - Urgent"      . 1)
                    ("2 - High"        . 2)
                    ("3 - Medium"      . 3)
                    ("4 - Low"         . 4)
                    ("0 - No priority" . 0)))
         (sel (completing-read (or prompt "Priority: ") choices nil t)))
    (cdr (assoc sel choices))))

(defun linear-transient--pick-assignee (team-id &optional prompt allow-none)
  "Prompt for an assignee in TEAM-ID.
Returns member alist, `:unassign' if ALLOW-NONE and user picked Unassigned."
  (let* ((members (or (and team-id (linear-cache-team-members team-id))
                      (linear-cache-all-members)))
         (viewer (linear-cache-viewer))
         (choices nil))
    (when allow-none
      (push (cons "<Unassigned>" :unassign) choices))
    (when viewer
      (push (cons (format "@me (%s)" (or (alist-get 'name viewer)
                                         (alist-get 'displayName viewer)))
                  viewer)
            choices))
    (dolist (m members)
      (unless (and viewer (equal (alist-get 'id m) (alist-get 'id viewer)))
        (push (cons (format "%s (%s)"
                            (or (alist-get 'name m) (alist-get 'displayName m))
                            (or (alist-get 'email m) ""))
                    m)
              choices)))
    (setq choices (nreverse choices))
    (let ((sel (completing-read (or prompt "Assignee: ") choices nil t)))
      (cdr (assoc sel choices)))))

(defun linear-transient--pick-project (&optional prompt allow-none)
  "Prompt for a Linear project.
Returns project alist, or `:none' when ALLOW-NONE and user picks <No Project>."
  (let ((choices (mapcar (lambda (p)
                           (cons (alist-get 'name p) p))
                         (linear-cache-projects))))
    (when allow-none
      (setq choices (cons (cons "<No Project>" :none) choices)))
    (let ((sel (completing-read (or prompt "Project: ") choices nil t)))
      (cdr (assoc sel choices)))))

(defun linear-transient--pick-labels (team-id &optional prompt)
  "Prompt for one or more labels in TEAM-ID and return list of label alists."
  (let* ((labels (linear-cache-team-labels team-id))
         (choices (mapcar (lambda (l) (cons (alist-get 'name l) l)) labels))
         (selected (completing-read-multiple
                    (or prompt "Labels (comma-separated, empty to clear): ")
                    choices nil t)))
    (delq nil (mapcar (lambda (name) (cdr (assoc name choices))) selected))))

(defun linear-transient--pick-issue (&optional prompt exclude-ids)
  "Prompt for an issue from cached scope issues, excluding EXCLUDE-IDS."
  (let* ((scope (linear-transient--context-scope))
         (pool (if scope
                   (linear-cache-scope-issues scope)
                 (let ((all nil))
                   (maphash (lambda (k v)
                              (when (equal k (alist-get 'id v))
                                (push v all)))
                            linear-cache--issues)
                   all)))
         (candidates (seq-remove (lambda (i)
                                   (member (alist-get 'id i) exclude-ids))
                                 pool))
         (choices (mapcar (lambda (i)
                            (cons (format "%s [%s] %s"
                                          (alist-get 'identifier i)
                                          (or (alist-get 'name (alist-get 'state i)) "?")
                                          (or (alist-get 'title i) ""))
                                  i))
                          candidates)))
    (unless choices
      (user-error "No candidate issues available in current scope"))
    (let ((sel (completing-read (or prompt "Issue: ") choices nil t)))
      (cdr (assoc sel choices)))))

;;; Bulk Mutation Helper

(defun linear-transient--apply-update-to-targets (targets input-fn label)
  "Apply `issueUpdate' to each issue in TARGETS.
INPUT-FN is called as (INPUT-FN ISSUE) and returns an input hash-table.
LABEL describes the change for the confirmation/status message."
  (let ((remaining (length targets))
        (succeeded 0))
    (dolist (issue targets)
      (let ((id (alist-get 'id issue))
            (ident (alist-get 'identifier issue))
            (input (funcall input-fn issue)))
        (linear-api-update-issue
         id input
         (lambda (updated)
           (cl-incf succeeded)
           (cl-decf remaining)
           (linear-cache-put-issue updated)
           (when (zerop remaining)
             (linear-list-refresh-all-buffers)
             (linear-issue-refresh-all-buffers)
             (message "Updated %s on %d issue%s"
                      label succeeded (if (= succeeded 1) "" "s"))))
         (lambda (err)
           (cl-decf remaining)
           (message "Failed updating %s: %s" ident err)
           (when (zerop remaining)
             (linear-list-refresh-all-buffers)
             (linear-issue-refresh-all-buffers))))))))

;;; Quick State Command (`s`)

;;;###autoload
(defun linear-set-state ()
  "Quickly change workflow state on marked issues or the issue at point."
  (interactive)
  (let* ((targets (linear-transient--require-targets))
         (team-id (linear-transient--default-team-id targets))
         (state (linear-transient--pick-state
                 team-id
                 (format "Set state (%s): " (linear-transient--target-description)))))
    (when state
      (linear-transient--apply-update-to-targets
       targets
       (lambda (_i) (linear-api--make-vars "stateId" (alist-get 'id state)))
       (format "state -> %s" (alist-get 'name state))))))

;;; Edit Issue Transient (`e`)

(defun linear-edit-set-priority ()
  "Set priority on target issue(s)."
  (interactive)
  (let* ((targets (linear-transient--require-targets))
         (pri (linear-transient--pick-priority)))
    (linear-transient--apply-update-to-targets
     targets
     (lambda (_i) (linear-api--make-vars "priority" pri))
     (format "priority -> %s" (linear-list-priority-name pri)))))

(defun linear-edit-set-assignee ()
  "Set or clear assignee on target issue(s)."
  (interactive)
  (let* ((targets (linear-transient--require-targets))
         (team-id (linear-transient--default-team-id targets))
         (choice (linear-transient--pick-assignee team-id "Assignee: " t)))
    (linear-transient--apply-update-to-targets
     targets
     (lambda (_i)
       (linear-api--make-vars
        "assigneeId" (if (eq choice :unassign) :null (alist-get 'id choice))))
     (if (eq choice :unassign)
         "assignee -> Unassigned"
       (format "assignee -> %s" (alist-get 'name choice))))))

(defun linear-edit-set-project ()
  "Move target issue(s) to another project (or clear project)."
  (interactive)
  (let* ((targets (linear-transient--require-targets))
         (choice (linear-transient--pick-project "Move to project: " t)))
    (linear-transient--apply-update-to-targets
     targets
     (lambda (_i)
       (linear-api--make-vars
        "projectId" (if (eq choice :none) :null (alist-get 'id choice))))
     (if (eq choice :none)
         "project -> None"
       (format "project -> %s" (alist-get 'name choice))))))

(defun linear-edit-set-labels ()
  "Replace labels on target issue(s)."
  (interactive)
  (let* ((targets (linear-transient--require-targets))
         (team-id (linear-transient--default-team-id targets))
         (labels (linear-transient--pick-labels team-id))
         (ids (vconcat (mapcar (lambda (l) (alist-get 'id l)) labels))))
    (linear-transient--apply-update-to-targets
     targets
     (lambda (_i) (linear-api--make-vars "labelIds" ids))
     (if (zerop (length ids))
         "labels -> (cleared)"
       (format "labels -> %s"
               (mapconcat (lambda (l) (alist-get 'name l)) labels ", "))))))

(defun linear-edit-set-title ()
  "Edit title of a single target issue in the minibuffer."
  (interactive)
  (let* ((issue (linear-transient--require-single-target))
         (new-title (string-trim
                     (read-string (format "Title (%s): " (alist-get 'identifier issue))
                                  (alist-get 'title issue)))))
    (when (string-empty-p new-title)
      (user-error "Title cannot be empty"))
    (linear-transient--apply-update-to-targets
     (list issue)
     (lambda (_i) (linear-api--make-vars "title" new-title))
     "title")))

(defun linear-edit-open-description ()
  "Open `linear-edit-mode' for a single target issue's description."
  (interactive)
  (let ((issue (linear-transient--require-single-target)))
    (if (assq 'description issue)
        (linear-edit-description issue)
      (linear-api-fetch-issue
       (alist-get 'id issue)
       (lambda (full)
         (linear-cache-put-issue full)
         (linear-edit-description full))))))

(defun linear-edit-open-title-and-description ()
  "Open `linear-edit-mode' for a single target issue's title & description."
  (interactive)
  (let ((issue (linear-transient--require-single-target)))
    (if (assq 'description issue)
        (linear-edit-title-and-description issue)
      (linear-api-fetch-issue
       (alist-get 'id issue)
       (lambda (full)
         (linear-cache-put-issue full)
         (linear-edit-title-and-description full))))))

(defun linear-edit-open-comment ()
  "Open `linear-edit-mode' to post a comment on a single target issue."
  (interactive)
  (let ((issue (linear-transient--require-single-target)))
    (linear-edit-comment issue)))

(defun linear-edit-archive-targets ()
  "Soft-delete (archive) target issue(s) after confirmation."
  (interactive)
  (let* ((targets (linear-transient--require-targets))
         (idents (mapcar (lambda (i) (alist-get 'identifier i)) targets)))
    (when (y-or-n-p (format "Archive (soft-delete) %d issue%s (%s)? "
                            (length targets)
                            (if (= (length targets) 1) "" "s")
                            (string-join idents ", ")))
      (let ((remaining (length targets))
            (succeeded 0))
        (dolist (issue targets)
          (let ((id (alist-get 'id issue)))
            (linear-api-archive-issue
             id
             (lambda (_archived)
               (cl-incf succeeded)
               (cl-decf remaining)
               (linear-cache-remove-issue id)
               (when (zerop remaining)
                 (linear-list-refresh-all-buffers)
                 (message "Archived %d issue%s"
                          succeeded (if (= succeeded 1) "" "s")))))))))))

(defun linear-edit-hard-delete-targets ()
  "Permanently delete target issue(s) after strict `yes-or-no-p' confirmation."
  (interactive)
  (let* ((targets (linear-transient--require-targets))
         (idents (mapcar (lambda (i) (alist-get 'identifier i)) targets)))
    (when (yes-or-no-p (format "PERMANENTLY delete %d issue%s (%s)? This cannot be undone! "
                               (length targets)
                               (if (= (length targets) 1) "" "s")
                               (string-join idents ", ")))
      (let ((remaining (length targets))
            (succeeded 0))
        (dolist (issue targets)
          (let ((id (alist-get 'id issue)))
            (linear-api-delete-issue
             id
             (lambda (_deleted)
               (cl-incf succeeded)
               (cl-decf remaining)
               (linear-cache-remove-issue id)
               (when (zerop remaining)
                 (linear-list-refresh-all-buffers)
                 (message "Permanently deleted %d issue%s"
                          succeeded (if (= succeeded 1) "" "s")))))))))))

;;;###autoload
(transient-define-prefix linear-edit-transient ()
  "Edit fields, prose, or archive/delete Linear issue(s)."
  [:description
   (lambda () (format "Edit: %s" (linear-transient--target-description)))
   ["Fields (single or bulk)"
    ("s" "State" linear-set-state)
    ("p" "Priority" linear-edit-set-priority)
    ("a" "Assignee" linear-edit-set-assignee)
    ("P" "Project" linear-edit-set-project)
    ("l" "Labels" linear-edit-set-labels)]
   ["Content (single issue)"
    ("t" "Title" linear-edit-set-title)
    ("d" "Description (buffer)" linear-edit-open-description)
    ("e" "Title & Description" linear-edit-open-title-and-description)
    ("C" "Add comment" linear-edit-open-comment)]
   ["Lifecycle"
    ("x" "Archive (soft delete)" linear-edit-archive-targets)
    ("X" "Delete permanently!" linear-edit-hard-delete-targets)]])

;;; Create Issue Transient (`c`)

(defun linear-transient--read-team (prompt _initial _history)
  "Transient reader for Linear team key/name."
  (let* ((choices (mapcar (lambda (tm)
                            (cons (format "%s (%s)" (alist-get 'key tm) (alist-get 'name tm))
                                  (alist-get 'key tm)))
                          (linear-cache-teams)))
         (sel (completing-read prompt choices nil t)))
    (cdr (assoc sel choices))))

(defun linear-transient--read-project (prompt _initial _history)
  "Transient reader for Linear project name."
  (let* ((choices (mapcar (lambda (p) (alist-get 'name p))
                          (linear-cache-projects))))
    (completing-read prompt choices nil t)))

(defun linear-transient--read-state (prompt _initial _history)
  "Transient reader for workflow state name."
  (let* ((team-id (linear-transient--default-team-id))
         (states (or (and team-id (linear-cache-team-states team-id))
                     (linear-cache-all-states)))
         (choices (mapcar (lambda (s) (alist-get 'name s)) states)))
    (completing-read prompt choices nil t)))

(defun linear-transient--read-priority (prompt _initial _history)
  "Transient reader for priority name."
  (completing-read prompt '("Urgent" "High" "Medium" "Low" "None") nil t))

(defun linear-transient--read-assignee (prompt _initial _history)
  "Transient reader for assignee name."
  (let* ((team-id (linear-transient--default-team-id))
         (members (or (and team-id (linear-cache-team-members team-id))
                      (linear-cache-all-members)))
         (choices (cons "@me"
                        (mapcar (lambda (m)
                                  (or (alist-get 'name m)
                                      (alist-get 'displayName m)))
                                members))))
    (completing-read prompt choices nil t)))

(defun linear-transient--read-labels (prompt _initial _history)
  "Transient reader for comma-separated label names."
  (let* ((team-id (linear-transient--default-team-id))
         (labels (linear-cache-team-labels team-id))
         (choices (mapcar (lambda (l) (alist-get 'name l)) labels))
         (sel (completing-read-multiple prompt choices nil t)))
    (string-join sel ",")))

(defun linear-transient--read-parent (prompt _initial _history)
  "Transient reader for parent issue identifier."
  (let ((issue (linear-transient--pick-issue prompt)))
    (alist-get 'identifier issue)))

(transient-define-argument linear-create:--team ()
  :description "Team"
  :class 'transient-option
  :shortarg "-t"
  :argument "--team="
  :reader #'linear-transient--read-team)

(transient-define-argument linear-create:--project ()
  :description "Project"
  :class 'transient-option
  :shortarg "-P"
  :argument "--project="
  :reader #'linear-transient--read-project)

(transient-define-argument linear-create:--state ()
  :description "State"
  :class 'transient-option
  :shortarg "-s"
  :argument "--state="
  :reader #'linear-transient--read-state)

(transient-define-argument linear-create:--priority ()
  :description "Priority"
  :class 'transient-option
  :shortarg "-p"
  :argument "--priority="
  :reader #'linear-transient--read-priority)

(transient-define-argument linear-create:--assignee ()
  :description "Assignee"
  :class 'transient-option
  :shortarg "-a"
  :argument "--assignee="
  :reader #'linear-transient--read-assignee)

(transient-define-argument linear-create:--labels ()
  :description "Labels"
  :class 'transient-option
  :shortarg "-l"
  :argument "--labels="
  :reader #'linear-transient--read-labels)

(transient-define-argument linear-create:--parent ()
  :description "Parent issue"
  :class 'transient-option
  :shortarg "-u"
  :argument "--parent="
  :reader #'linear-transient--read-parent)

(defun linear-transient--build-create-input (args)
  "Build `IssueCreateInput' hash-table from transient ARGS."
  (let* ((team-arg (transient-arg-value "--team=" args))
         (proj-arg (transient-arg-value "--project=" args))
         (state-arg (transient-arg-value "--state=" args))
         (pri-arg (transient-arg-value "--priority=" args))
         (asgn-arg (transient-arg-value "--assignee=" args))
         (labels-arg (transient-arg-value "--labels=" args))
         (parent-arg (transient-arg-value "--parent=" args))
         (proj (or (and proj-arg (linear-cache-find-project proj-arg))
                   (when-let* ((pid (linear-transient--default-project-id)))
                     (linear-cache-find-project pid))))
         (team (or (and team-arg (linear-cache-find-team team-arg))
                   (and proj (car (linear-cache-project-teams proj)))
                   (when-let* ((tid (linear-transient--default-team-id)))
                     (linear-cache-find-team tid))
                   (car (linear-cache-teams))))
         (team-id (alist-get 'id team))
         (input (make-hash-table :test #'equal)))
    (unless team-id
      (user-error "Cannot determine Linear team; refresh metadata or pass --team"))
    (puthash "teamId" team-id input)
    (when proj
      (puthash "projectId" (alist-get 'id proj) input))
    (when state-arg
      (when-let* ((st (seq-find (lambda (s) (equal (alist-get 'name s) state-arg))
                                (linear-cache-team-states team-id))))
        (puthash "stateId" (alist-get 'id st) input)))
    (when pri-arg
      (puthash "priority"
               (pcase pri-arg
                 ("Urgent" 1) ("High" 2) ("Medium" 3) ("Low" 4) (_ 0))
               input))
    (when asgn-arg
      (let ((member-obj
             (if (equal asgn-arg "@me")
                 (linear-cache-viewer)
               (seq-find (lambda (m)
                           (or (equal (alist-get 'name m) asgn-arg)
                               (equal (alist-get 'displayName m) asgn-arg)))
                         (linear-cache-team-members team-id)))))
        (when member-obj
          (puthash "assigneeId" (alist-get 'id member-obj) input))))
    (when (and labels-arg (not (string-empty-p labels-arg)))
      (let* ((names (split-string labels-arg "," t "[ \t]+"))
             (team-labels (linear-cache-team-labels team-id))
             (ids (delq nil
                        (mapcar (lambda (n)
                                  (alist-get 'id
                                             (seq-find (lambda (l)
                                                         (equal (alist-get 'name l) n))
                                                       team-labels)))
                                names))))
        (when ids
          (puthash "labelIds" (vconcat ids) input))))
    (when parent-arg
      (when-let* ((parent (linear-cache-get-issue parent-arg)))
        (puthash "parentId" (alist-get 'id parent) input)))
    input))

(defun linear-create-in-buffer (&optional args)
  "Compose a new Linear issue in `linear-edit-mode' with transient ARGS."
  (interactive (list (transient-args 'linear-create-transient)))
  (let ((input (linear-transient--build-create-input args))
        (scope (linear-transient--context-scope)))
    (linear-edit-new-issue input scope)))

(defun linear-create-quick (&optional args)
  "Quickly create a Linear issue from the minibuffer with transient ARGS."
  (interactive (list (transient-args 'linear-create-transient)))
  (let* ((input (linear-transient--build-create-input args))
         (scope (linear-transient--context-scope))
         (title (string-trim (read-string "Issue title: "))))
    (when (string-empty-p title)
      (user-error "Issue title cannot be empty"))
    (puthash "title" title input)
    (linear-api-create-issue
     input
     (lambda (issue)
       (if scope
           (linear-cache-add-issue-to-scope scope issue)
         (linear-cache-put-issue issue))
       (linear-list-refresh-all-buffers)
       (message "Created %s: %s"
                (alist-get 'identifier issue)
                (alist-get 'title issue))))))

;;;###autoload
(transient-define-prefix linear-create-transient ()
  "Create a new Linear issue."
  ["Options"
   (linear-create:--team)
   (linear-create:--project)
   (linear-create:--state)
   (linear-create:--priority)
   (linear-create:--assignee)
   (linear-create:--labels)
   (linear-create:--parent)]
  ["Create"
   ("c" "Compose in edit buffer (title + description)" linear-create-in-buffer)
   ("q" "Quick create (title only)" linear-create-quick)])

;;; Issue Linking & Relations Transient (`L`)

(defun linear-link--resolve-endpoints ()
  "Determine (SOURCES . TARGET) for linking.
If in `linear-list-mode' with marked issues AND cursor on an unmarked issue,
returns (MARKED-ISSUES . ISSUE-AT-POINT).
Otherwise returns ((CURRENT-ISSUE) . nil) meaning target will be prompted."
  (if (derived-mode-p 'linear-list-mode)
      (let ((marked (linear-list-marked-issues ?*))
            (at-pt (linear-list-issue-at-point)))
        (cond
         ((and marked at-pt
               (not (member (alist-get 'id at-pt)
                            (mapcar (lambda (i) (alist-get 'id i)) marked))))
          (cons marked at-pt))
         (marked
          (cons marked nil))
         (at-pt
          (cons (list at-pt) nil))
         (t
          (user-error "No issue marked or at point"))))
    (let ((cur (linear-transient--require-single-target)))
      (cons (list cur) nil))))

(defun linear-link--header-description ()
  "Header description for `linear-link-transient'."
  (condition-case nil
      (pcase-let ((`(,sources . ,target) (linear-link--resolve-endpoints)))
        (let ((src-str (mapconcat (lambda (i) (alist-get 'identifier i)) sources ", ")))
          (if target
              (format "Link marked [%s]  -->  %s (%s)"
                      src-str
                      (alist-get 'identifier target)
                      (truncate-string-to-width (or (alist-get 'title target) "")
                                                32 nil nil "…"))
            (format "Link %s  -->  (select target)" src-str))))
    (error "Link Linear issues")))

(defun linear-link--create-relation (rel-type &optional inverse)
  "Create relation REL-TYPE between resolved sources and target.
When INVERSE is non-nil, swaps issueId and relatedIssueId (for `blocked by')."
  (pcase-let* ((`(,sources . ,maybe-target) (linear-link--resolve-endpoints))
               (src-ids (mapcar (lambda (i) (alist-get 'id i)) sources))
               (target (or maybe-target
                           (linear-transient--pick-issue
                            (format "Target issue (%s): "
                                    (if inverse "blocked by" rel-type))
                            src-ids)))
               (target-id (alist-get 'id target))
               (target-ident (alist-get 'identifier target))
               (remaining (length sources))
               (succeeded 0))
    (dolist (src sources)
      (let* ((src-id (alist-get 'id src))
             (from-id (if inverse target-id src-id))
             (to-id (if inverse src-id target-id)))
        (linear-api-create-relation
         from-id to-id rel-type
         (lambda (_rel)
           (cl-incf succeeded)
           (cl-decf remaining)
           (when (zerop remaining)
             (message "Linked %d issue%s (%s %s)"
                      succeeded (if (= succeeded 1) "" "s")
                      (if inverse "blocked by" rel-type)
                      target-ident)
             (dolist (buf (buffer-list))
               (with-current-buffer buf
                 (when (derived-mode-p 'linear-issue-mode)
                   (linear-issue-refresh))))))
         (lambda (err)
           (cl-decf remaining)
           (message "Link failed for %s: %s" (alist-get 'identifier src) err)))))))

(defun linear-link-blocks ()
  "Mark source issue(s) as blocking target issue."
  (interactive)
  (linear-link--create-relation "blocks" nil))

(defun linear-link-blocked-by ()
  "Mark source issue(s) as blocked by target issue."
  (interactive)
  (linear-link--create-relation "blocks" t))

(defun linear-link-relates-to ()
  "Mark source issue(s) as related to target issue."
  (interactive)
  (linear-link--create-relation "related" nil))

(defun linear-link-duplicate-of ()
  "Mark source issue(s) as duplicate of target issue."
  (interactive)
  (linear-link--create-relation "duplicate" nil))

(defun linear-link-set-parent ()
  "Set parent issue for source issue(s)."
  (interactive)
  (pcase-let* ((`(,sources . ,maybe-target) (linear-link--resolve-endpoints))
               (src-ids (mapcar (lambda (i) (alist-get 'id i)) sources))
               (parent (or maybe-target
                           (linear-transient--pick-issue "Parent issue: " src-ids))))
    (linear-transient--apply-update-to-targets
     sources
     (lambda (_i) (linear-api--make-vars "parentId" (alist-get 'id parent)))
     (format "parent -> %s" (alist-get 'identifier parent)))))

(defun linear-link-clear-parent ()
  "Clear parent issue from target issue(s)."
  (interactive)
  (let ((targets (linear-transient--require-targets)))
    (linear-transient--apply-update-to-targets
     targets
     (lambda (_i) (linear-api--make-vars "parentId" :null))
     "parent -> (none)")))

(defun linear-link-unlink ()
  "Pick an existing relation on the current issue and remove it."
  (interactive)
  (let* ((issue (linear-transient--require-single-target))
         (id (alist-get 'id issue))
         (do-unlink
          (lambda (full-issue)
            (let* ((rels (linear-issue--collect-relations full-issue))
                   (choices (mapcar (lambda (r)
                                      (let ((tgt (plist-get r :target)))
                                        (cons (format "%s %s — %s"
                                                      (plist-get r :label)
                                                      (alist-get 'identifier tgt)
                                                      (alist-get 'title tgt))
                                              (plist-get r :relation-id))))
                                    rels)))
              (unless choices
                (user-error "Issue %s has no relations to unlink"
                            (alist-get 'identifier full-issue)))
              (let* ((sel (completing-read "Remove relation: " choices nil t))
                     (rel-id (cdr (assoc sel choices))))
                (linear-api-delete-relation
                 rel-id
                 (lambda (_deleted)
                   (message "Removed relation: %s" sel)
                   (dolist (buf (buffer-list))
                     (with-current-buffer buf
                       (when (derived-mode-p 'linear-issue-mode)
                         (linear-issue-refresh)))))))))))
    (if (or (assq 'relations issue) (assq 'inverseRelations issue))
        (funcall do-unlink issue)
      (linear-api-fetch-issue
       id
       (lambda (full)
         (linear-cache-put-issue full)
         (funcall do-unlink full))))))

;;;###autoload
(transient-define-prefix linear-link-transient ()
  "Link or unlink Linear issues (supports marked issues -> point)."
  [:description linear-link--header-description
   ["Relations"
    ("b" "Blocks" linear-link-blocks)
    ("B" "Blocked by" linear-link-blocked-by)
    ("r" "Relates to" linear-link-relates-to)
    ("d" "Duplicate of" linear-link-duplicate-of)]
   ["Hierarchy & Unlink"
    ("p" "Set parent issue" linear-link-set-parent)
    ("P" "Clear parent issue" linear-link-clear-parent)
    ("u" "Unlink existing relation" linear-link-unlink)]])

;;; Filter & Sort Transients (`f` and `S`)

(defun linear-filter--require-list-buffer ()
  "Ensure current buffer is `linear-list-mode'."
  (unless (derived-mode-p 'linear-list-mode)
    (user-error "Filters only apply in a Linear issue list buffer")))

(defun linear-filter-by-query ()
  "Filter issues by text substring (empty clears)."
  (interactive)
  (linear-filter--require-list-buffer)
  (let ((q (read-string "Filter text (empty to clear): "
                        (or (plist-get linear-list--filter :query) ""))))
    (setq linear-list--filter
          (plist-put linear-list--filter :query (unless (string-empty-p q) q)))
    (linear-list-render)))

(defun linear-filter-by-me ()
  "Toggle filter for issues assigned to the current Linear user."
  (interactive)
  (linear-filter--require-list-buffer)
  (let ((cur (plist-get linear-list--filter :assignee)))
    (setq linear-list--filter
          (plist-put linear-list--filter :assignee (if (eq cur 'me) nil 'me)))
    (linear-list-render)))

(defun linear-filter-by-assignee ()
  "Filter issues by a chosen assignee (or unassigned)."
  (interactive)
  (linear-filter--require-list-buffer)
  (let* ((team-id (linear-transient--default-team-id))
         (choice (linear-transient--pick-assignee team-id "Filter assignee: " t))
         (val (cond
               ((eq choice :unassign) 'unassigned)
               (choice (alist-get 'id choice))
               (t nil))))
    (setq linear-list--filter (plist-put linear-list--filter :assignee val))
    (linear-list-render)))

(defun linear-filter-by-priority ()
  "Filter issues by priority."
  (interactive)
  (linear-filter--require-list-buffer)
  (let ((pri (linear-transient--pick-priority "Filter priority: ")))
    (setq linear-list--filter (plist-put linear-list--filter :priority pri))
    (linear-list-render)))

(defun linear-filter-by-label ()
  "Filter issues by label."
  (interactive)
  (linear-filter--require-list-buffer)
  (let* ((team-id (linear-transient--default-team-id))
         (labels (linear-cache-team-labels team-id))
         (names (mapcar (lambda (l) (alist-get 'name l)) labels))
         (sel (completing-read "Filter label: " names nil t)))
    (setq linear-list--filter (plist-put linear-list--filter :label sel))
    (linear-list-render)))

(defun linear-filter-clear ()
  "Clear all active issue list filters."
  (interactive)
  (linear-filter--require-list-buffer)
  (setq linear-list--filter nil)
  (linear-list-render)
  (message "Cleared all filters"))

;;;###autoload
(transient-define-prefix linear-filter-transient ()
  "Filter issues in the current Linear list buffer."
  [:description
   (lambda ()
     (format "Filter (active: %s)"
             (if (derived-mode-p 'linear-list-mode)
                 (linear-list--format-filter-summary)
               "n/a")))
   ("q" "Search text" linear-filter-by-query)
   ("m" "Toggle assigned to @me" linear-filter-by-me)
   ("a" "Assignee" linear-filter-by-assignee)
   ("p" "Priority" linear-filter-by-priority)
   ("l" "Label" linear-filter-by-label)
   ("c" "Clear all filters" linear-filter-clear)])

(defun linear-sort--set (key)
  "Set list sort order to KEY and re-render."
  (linear-filter--require-list-buffer)
  (setq linear-list--sort key)
  (linear-list-render)
  (message "Sorted by %s" key))

(defun linear-sort-by-priority () "Sort by priority." (interactive) (linear-sort--set 'priority))
(defun linear-sort-by-updated () "Sort by updated date." (interactive) (linear-sort--set 'updated))
(defun linear-sort-by-created () "Sort by created date." (interactive) (linear-sort--set 'created))
(defun linear-sort-by-identifier () "Sort by identifier." (interactive) (linear-sort--set 'identifier))
(defun linear-sort-by-title () "Sort by title." (interactive) (linear-sort--set 'title))

;;;###autoload
(transient-define-prefix linear-sort-transient ()
  "Sort issues within each workflow status group."
  ["Sort by"
   ("p" "Priority" linear-sort-by-priority)
   ("u" "Recently updated" linear-sort-by-updated)
   ("c" "Recently created" linear-sort-by-created)
   ("i" "Identifier" linear-sort-by-identifier)
   ("t" "Title" linear-sort-by-title)])

;;; Top-Level Dispatch Hub (`?`)

(defun linear-refresh (&optional force-bootstrap)
  "Refresh the current Linear view (issue detail or issue list).
With prefix argument FORCE-BOOTSTRAP in a list buffer, also refresh
workspace metadata."
  (interactive "P")
  (if (derived-mode-p 'linear-issue-mode)
      (linear-issue-refresh)
    (linear-list-refresh force-bootstrap)))

;;;###autoload
(transient-define-prefix linear-dispatch ()
  "Top-level Magit-style command hub for Linear."
  [["Issues"
    ("c" "Create issue" linear-create-transient)
    ("e" "Edit issue(s)" linear-edit-transient)
    ("s" "Quick set state" linear-set-state)
    ("L" "Link / relate issues" linear-link-transient)
    ("Y" "Share (link / agent context)" linear-share-transient)]
   ["View & Scope"
    ("P" "Set / switch project scope" linear-set-project)
    ("f" "Filter issues" linear-filter-transient)
    ("S" "Sort issues" linear-sort-transient)
    ("r" "Refresh" linear-refresh)
    ("A" "Auth / OAuth login" linear-auth-transient)
    ("I" "Manual (Info)" linear-info)]
   ["Dired Marks"
    ("m" "Mark" linear-list-mark)
    ("u" "Unmark" linear-list-unmark)
    ("U" "Unmark all" linear-list-unmark-all)
    ("d" "Flag soft-delete" linear-list-flag-delete)
    ("x" "Execute flagged archives" linear-list-execute-flagged)]])

(provide 'linear-transient)
;;; linear-transient.el ends here
