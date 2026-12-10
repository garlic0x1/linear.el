;;; linear-cache.el --- In-memory metadata and issue cache for linear.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: linear.el contributors
;; Keywords: tools

;;; Commentary:

;; Caches Linear workspace metadata (viewer, teams, workflow states, labels,
;; members, projects) and issue objects so completion menus and list/detail
;; views stay instantaneous.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'linear-api)

(defvar linear-cache--viewer nil
  "Cached viewer alist.")

(defvar linear-cache--teams nil
  "Cached list of team alists (each containing states, labels, members).")

(defvar linear-cache--projects nil
  "Cached list of project alists.")

(defvar linear-cache--issues (make-hash-table :test #'equal)
  "Hash table mapping issue ID (and identifier) -> issue alist.")

(defvar linear-cache--scope-issues (make-hash-table :test #'equal)
  "Hash table mapping scope key (e.g. \"project:ID\") -> list of issue IDs.")

(defvar linear-cache--bootstrapped nil
  "Non-nil when bootstrap metadata has been fetched.")

(defvar linear-cache--team-meta-loaded (make-hash-table :test #'equal)
  "Hash table of team IDs whose states, labels, and members are cached.")

(defun linear-cache-clear ()
  "Clear all cached Linear metadata and issues."
  (interactive)
  (setq linear-cache--viewer nil
        linear-cache--teams nil
        linear-cache--projects nil
        linear-cache--bootstrapped nil)
  (clrhash linear-cache--team-meta-loaded)
  (clrhash linear-cache--issues)
  (clrhash linear-cache--scope-issues))

(defun linear-cache-load-bootstrap (data)
  "Populate metadata cache from GraphQL bootstrap DATA alist."
  (let ((existing-by-id (make-hash-table :test #'equal)))
    (dolist (tm linear-cache--teams)
      (when-let* ((id (alist-get 'id tm)))
        (puthash id tm existing-by-id)))
    (setq linear-cache--viewer (alist-get 'viewer data)
          linear-cache--projects (alist-get 'nodes (alist-get 'projects data))
          linear-cache--teams
          (mapcar
           (lambda (tm)
             (let* ((id (alist-get 'id tm))
                    (prev (and id (gethash id existing-by-id))))
               (cond
                ((assq 'states tm)
                 (when id (puthash id t linear-cache--team-meta-loaded))
                 tm)
                ((and prev (gethash id linear-cache--team-meta-loaded))
                 prev)
                (t tm))))
           (alist-get 'nodes (alist-get 'teams data)))
          linear-cache--bootstrapped t)))

(defun linear-cache-merge-team-metadata (team)
  "Merge detailed TEAM alist (with states, labels, members) into cache."
  (when-let* ((id (alist-get 'id team)))
    (puthash id t linear-cache--team-meta-loaded)
    (let ((replaced nil))
      (setq linear-cache--teams
            (mapcar (lambda (existing)
                      (if (equal (alist-get 'id existing) id)
                          (progn (setq replaced t) team)
                        existing))
                    linear-cache--teams))
      (unless replaced
        (push team linear-cache--teams)))))

(defun linear-cache-ensure-bootstrap (callback &optional force error-callback)
  "Ensure bootstrap metadata is loaded, then call CALLBACK with no args.
When FORCE is non-nil, always re-fetch from Linear."
  (if (and linear-cache--bootstrapped (not force))
      (funcall callback)
    (when force
      (clrhash linear-cache--team-meta-loaded))
    (linear-api-fetch-bootstrap
     (lambda (data)
       (linear-cache-load-bootstrap data)
       (funcall callback))
     error-callback)))

(defun linear-cache-ensure-team-metadata (team-ids callback &optional force error-callback)
  "Ensure states, labels, and members are cached for TEAM-IDS, then call CALLBACK.
When FORCE is non-nil, re-fetch metadata even if already cached."
  (let* ((unique (delete-dups (delq nil (copy-sequence team-ids))))
         (missing (if force
                      unique
                    (seq-remove (lambda (id)
                                  (gethash id linear-cache--team-meta-loaded))
                                unique))))
    (if (null missing)
        (when callback (funcall callback))
      (let ((remaining (length missing)))
        (dolist (tid missing)
          (linear-api-fetch-team-metadata
           tid
           (lambda (team)
             (linear-cache-merge-team-metadata team)
             (cl-decf remaining)
             (when (and (zerop remaining) callback)
               (funcall callback)))
           (lambda (err)
             (cl-decf remaining)
             (if error-callback
                 (funcall error-callback err)
               (message "Linear API error loading team metadata: %s" err))
             (when (and (zerop remaining) callback)
               (funcall callback)))))))))

;;; Metadata Accessors

(defun linear-cache-viewer ()
  "Return cached viewer alist."
  linear-cache--viewer)

(defun linear-cache-teams ()
  "Return cached list of team alists."
  linear-cache--teams)

(defun linear-cache-projects ()
  "Return cached list of project alists."
  linear-cache--projects)

(defun linear-cache-find-team (id-or-key-or-name)
  "Find team matching ID-OR-KEY-OR-NAME."
  (when id-or-key-or-name
    (seq-find (lambda (team)
                (or (equal (alist-get 'id team) id-or-key-or-name)
                    (equal (alist-get 'key team) id-or-key-or-name)
                    (equal (alist-get 'name team) id-or-key-or-name)))
              linear-cache--teams)))

(defun linear-cache-find-project (id-or-slug-or-name)
  "Find project matching ID-OR-SLUG-OR-NAME (case-insensitive on name/slug)."
  (when id-or-slug-or-name
    (let ((needle (downcase id-or-slug-or-name)))
      (seq-find (lambda (proj)
                  (or (equal (alist-get 'id proj) id-or-slug-or-name)
                      (equal (downcase (or (alist-get 'slugId proj) "")) needle)
                      (equal (downcase (or (alist-get 'name proj) "")) needle)))
                linear-cache--projects))))

(defun linear-cache-project-teams (project)
  "Return full cached team alists associated with PROJECT."
  (let* ((proj-team-refs (alist-get 'nodes (alist-get 'teams project)))
         (team-ids (mapcar (lambda (tm) (alist-get 'id tm)) proj-team-refs)))
    (or (seq-filter (lambda (tm) (member (alist-get 'id tm) team-ids))
                    linear-cache--teams)
        linear-cache--teams)))

(defun linear-cache-team-states (team-id)
  "Return workflow state alists for TEAM-ID sorted by category and position."
  (when-let* ((team (linear-cache-find-team team-id)))
    (let ((states (alist-get 'nodes (alist-get 'states team))))
      (linear-cache-sort-states states))))

(defun linear-cache-all-states (&optional team-ids)
  "Return deduplicated workflow states across TEAM-IDS (or all teams)."
  (let* ((teams (if team-ids
                    (seq-filter (lambda (tm) (member (alist-get 'id tm) team-ids))
                                linear-cache--teams)
                  linear-cache--teams))
         (seen (make-hash-table :test #'equal))
         (acc nil))
    (dolist (tm teams)
      (dolist (st (alist-get 'nodes (alist-get 'states tm)))
        (let ((id (alist-get 'id st)))
          (unless (gethash id seen)
            (puthash id t seen)
            (push st acc)))))
    (linear-cache-sort-states acc)))

(defconst linear-cache-state-type-order
  '(("started"   . 1)
    ("unstarted" . 2)
    ("backlog"   . 3)
    ("triage"    . 4)
    ("completed" . 5)
    ("canceled"  . 6))
  "Canonical display order of Linear workflow state types.")

(defun linear-cache-state-type-rank (state-type)
  "Return numeric sort rank for STATE-TYPE string."
  (or (cdr (assoc state-type linear-cache-state-type-order)) 99))

(defun linear-cache-sort-states (states)
  "Sort STATES by canonical workflow category then `position'."
  (sort (copy-sequence states)
        (lambda (a b)
          (let ((ra (linear-cache-state-type-rank (alist-get 'type a)))
                (rb (linear-cache-state-type-rank (alist-get 'type b))))
            (if (/= ra rb)
                (< ra rb)
              (< (or (alist-get 'position a) 0)
                 (or (alist-get 'position b) 0)))))))

(defun linear-cache-team-labels (team-id)
  "Return label alists for TEAM-ID."
  (when-let* ((team (linear-cache-find-team team-id)))
    (alist-get 'nodes (alist-get 'labels team))))

(defun linear-cache-team-members (team-id)
  "Return active member alists for TEAM-ID."
  (when-let* ((team (linear-cache-find-team team-id)))
    (seq-filter (lambda (m)
                  (let ((pair (assq 'active m)))
                    (or (null pair) (cdr pair))))
                (alist-get 'nodes (alist-get 'members team)))))

(defun linear-cache-all-members ()
  "Return deduplicated active members across all cached teams."
  (let ((seen (make-hash-table :test #'equal))
        (acc nil))
    (dolist (tm linear-cache--teams)
      (dolist (m (alist-get 'nodes (alist-get 'members tm)))
        (let ((id (alist-get 'id m)))
          (unless (gethash id seen)
            (puthash id t seen)
            (push m acc)))))
    (nreverse acc)))

;;; Issue Cache

(defun linear-cache-put-issue (issue)
  "Store ISSUE alist in the cache, merging with existing detail if summary-only."
  (when issue
    (let* ((id (alist-get 'id issue))
           (ident (alist-get 'identifier issue))
           (existing (and id (gethash id linear-cache--issues)))
           (merged (if (and existing (not (assq 'comments issue)))
                       ;; Preserve rich fields if updating from summary payload
                       (let ((copy (copy-alist issue)))
                         (dolist (key '(description comments relations inverseRelations children cycle))
                           (unless (assq key copy)
                             (when-let* ((pair (assq key existing)))
                               (push pair copy))))
                         copy)
                     issue)))
      (when id (puthash id merged linear-cache--issues))
      (when ident (puthash ident merged linear-cache--issues))
      merged)))

(defun linear-cache-get-issue (id-or-identifier)
  "Retrieve cached issue by ID-OR-IDENTIFIER."
  (gethash id-or-identifier linear-cache--issues))

(defun linear-cache-remove-issue (id-or-identifier)
  "Remove issue ID-OR-IDENTIFIER from issue cache and all scope lists."
  (when-let* ((issue (gethash id-or-identifier linear-cache--issues)))
    (let ((id (alist-get 'id issue))
          (ident (alist-get 'identifier issue)))
      (when id (remhash id linear-cache--issues))
      (when ident (remhash ident linear-cache--issues))
      (maphash (lambda (scope-key ids)
                 (puthash scope-key (delete id (copy-sequence ids))
                          linear-cache--scope-issues))
               linear-cache--scope-issues))))

(defun linear-cache-scope-key (scope)
  "Return canonical cache key string for SCOPE plist (:type :id ...)."
  (format "%s:%s" (plist-get scope :type) (plist-get scope :id)))

(defun linear-cache-put-scope-issues (scope issues)
  "Cache ISSUES list for SCOPE."
  (let ((ids nil))
    (dolist (issue issues)
      (unless (alist-get 'archivedAt issue)
        (linear-cache-put-issue issue)
        (push (alist-get 'id issue) ids)))
    (puthash (linear-cache-scope-key scope)
             (nreverse ids)
             linear-cache--scope-issues)))

(defun linear-cache-add-issue-to-scope (scope issue)
  "Add newly created ISSUE to SCOPE's cached issue list."
  (linear-cache-put-issue issue)
  (let* ((key (linear-cache-scope-key scope))
         (id (alist-get 'id issue))
         (existing (gethash key linear-cache--scope-issues)))
    (unless (member id existing)
      (puthash key (cons id existing) linear-cache--scope-issues))))

(defun linear-cache-scope-issues (scope)
  "Return cached issue alists for SCOPE."
  (let ((ids (gethash (linear-cache-scope-key scope) linear-cache--scope-issues)))
    (delq nil (mapcar #'linear-cache-get-issue ids))))

(provide 'linear-cache)
;;; linear-cache.el ends here
