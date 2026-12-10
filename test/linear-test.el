;;; linear-test.el --- ERT tests for linear.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Offline unit and integration tests for linear.el using mocked GraphQL
;; transport responses.

;;; Code:

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))
(require 'linear)

;;; Fixtures

(defconst linear-test--bootstrap-json
  "{
     \"data\": {
       \"viewer\": {\"id\": \"u-mira\", \"name\": \"Mira\", \"displayName\": \"mira\", \"email\": \"mira@example.com\"},
       \"teams\": {
         \"nodes\": [
           {
             \"id\": \"team-eng\",
             \"key\": \"ENG\",
             \"name\": \"Engineering\",
             \"states\": {
               \"nodes\": [
                 {\"id\": \"st-backlog\", \"name\": \"Backlog\", \"type\": \"backlog\", \"color\": \"#bbb\", \"position\": 1},
                 {\"id\": \"st-todo\", \"name\": \"Todo\", \"type\": \"unstarted\", \"color\": \"#ccc\", \"position\": 2},
                 {\"id\": \"st-prog\", \"name\": \"In Progress\", \"type\": \"started\", \"color\": \"#f2c94c\", \"position\": 3},
                 {\"id\": \"st-done\", \"name\": \"Done\", \"type\": \"completed\", \"color\": \"#5e6ad2\", \"position\": 4}
               ]
             },
             \"labels\": {
               \"nodes\": [
                 {\"id\": \"lbl-bug\", \"name\": \"bug\", \"color\": \"#eb5757\"},
                 {\"id\": \"lbl-ux\", \"name\": \"ux\", \"color\": \"#4ea7fc\"}
               ]
             },
             \"members\": {
               \"nodes\": [
                 {\"id\": \"u-mira\", \"name\": \"Mira\", \"displayName\": \"mira\", \"email\": \"mira@example.com\", \"active\": true},
                 {\"id\": \"u-alex\", \"name\": \"Alex\", \"displayName\": \"alex\", \"email\": \"alex@example.com\", \"active\": true},
                 {\"id\": \"u-old\", \"name\": \"Old User\", \"displayName\": \"old\", \"email\": \"old@example.com\", \"active\": false}
               ]
             }
           }
         ]
       },
       \"projects\": {
         \"nodes\": [
           {
             \"id\": \"proj-emacs\",
             \"name\": \"Linear Emacs Client\",
             \"slugId\": \"linear-emacs\",
             \"state\": \"started\",
             \"description\": \"Build an Emacs client\",
             \"teams\": {\"nodes\": [{\"id\": \"team-eng\", \"key\": \"ENG\", \"name\": \"Engineering\"}]}
           }
         ]
       }
     }
   }")

(defconst linear-test--project-issues-json
  "{
     \"data\": {
       \"project\": {
         \"id\": \"proj-emacs\",
         \"name\": \"Linear Emacs Client\",
         \"issues\": {
           \"pageInfo\": {\"hasNextPage\": false, \"endCursor\": null},
           \"nodes\": [
             {
               \"id\": \"iss-1\", \"identifier\": \"ENG-1\", \"number\": 1,
               \"title\": \"Build collapsible status groups\",
               \"priority\": 1, \"priorityLabel\": \"Urgent\",
               \"url\": \"https://linear.app/test/issue/ENG-1\",
               \"createdAt\": \"2026-12-01T10:00:00Z\", \"updatedAt\": \"2026-12-08T10:00:00Z\",
               \"archivedAt\": null,
               \"state\": {\"id\": \"st-prog\", \"name\": \"In Progress\", \"type\": \"started\", \"position\": 3},
               \"assignee\": {\"id\": \"u-mira\", \"name\": \"Mira\", \"displayName\": \"mira\"},
               \"team\": {\"id\": \"team-eng\", \"key\": \"ENG\", \"name\": \"Engineering\"},
               \"project\": {\"id\": \"proj-emacs\", \"name\": \"Linear Emacs Client\"},
               \"labels\": {\"nodes\": [{\"id\": \"lbl-ux\", \"name\": \"ux\"}]}
             },
             {
               \"id\": \"iss-2\", \"identifier\": \"ENG-2\", \"number\": 2,
               \"title\": \"Add transient link menu\",
               \"priority\": 2, \"priorityLabel\": \"High\",
               \"url\": \"https://linear.app/test/issue/ENG-2\",
               \"createdAt\": \"2026-12-02T10:00:00Z\", \"updatedAt\": \"2026-12-07T10:00:00Z\",
               \"archivedAt\": null,
               \"state\": {\"id\": \"st-todo\", \"name\": \"Todo\", \"type\": \"unstarted\", \"position\": 2},
               \"assignee\": {\"id\": \"u-alex\", \"name\": \"Alex\", \"displayName\": \"alex\"},
               \"team\": {\"id\": \"team-eng\", \"key\": \"ENG\", \"name\": \"Engineering\"},
               \"project\": {\"id\": \"proj-emacs\", \"name\": \"Linear Emacs Client\"},
               \"labels\": {\"nodes\": [{\"id\": \"lbl-bug\", \"name\": \"bug\"}]}
             },
             {
               \"id\": \"iss-3\", \"identifier\": \"ENG-3\", \"number\": 3,
               \"title\": \"Shipped feature\",
               \"priority\": 4, \"priorityLabel\": \"Low\",
               \"url\": \"https://linear.app/test/issue/ENG-3\",
               \"createdAt\": \"2026-12-01T08:00:00Z\", \"updatedAt\": \"2026-12-03T08:00:00Z\",
               \"archivedAt\": null,
               \"state\": {\"id\": \"st-done\", \"name\": \"Done\", \"type\": \"completed\", \"position\": 4},
               \"assignee\": null,
               \"team\": {\"id\": \"team-eng\", \"key\": \"ENG\", \"name\": \"Engineering\"},
               \"project\": {\"id\": \"proj-emacs\", \"name\": \"Linear Emacs Client\"},
               \"labels\": {\"nodes\": []}
             }
           ]
         }
       }
     }
   }")

(defconst linear-test--issue-detail-json
  "{
     \"data\": {
       \"issue\": {
         \"id\": \"iss-1\", \"identifier\": \"ENG-1\", \"number\": 1,
         \"title\": \"Build collapsible status groups\",
         \"description\": \"Supports **TAB** and Evil `za`/`zM`/`zR`.\",
         \"priority\": 1, \"priorityLabel\": \"Urgent\",
         \"url\": \"https://linear.app/test/issue/ENG-1\",
         \"createdAt\": \"2026-12-01T10:00:00Z\", \"updatedAt\": \"2026-12-08T10:00:00Z\",
         \"state\": {\"id\": \"st-prog\", \"name\": \"In Progress\", \"type\": \"started\", \"position\": 3},
         \"assignee\": {\"id\": \"u-mira\", \"name\": \"Mira\", \"displayName\": \"mira\"},
         \"team\": {\"id\": \"team-eng\", \"key\": \"ENG\", \"name\": \"Engineering\"},
         \"project\": {\"id\": \"proj-emacs\", \"name\": \"Linear Emacs Client\"},
         \"labels\": {\"nodes\": [{\"id\": \"lbl-ux\", \"name\": \"ux\"}]},
         \"parent\": {\"id\": \"iss-0\", \"identifier\": \"ENG-0\", \"title\": \"Epic\", \"state\": {\"id\": \"st-prog\", \"name\": \"In Progress\", \"type\": \"started\"}},
         \"children\": {\"nodes\": []},
         \"relations\": {
           \"nodes\": [
             {\"id\": \"rel-1\", \"type\": \"blocks\", \"relatedIssue\": {\"id\": \"iss-2\", \"identifier\": \"ENG-2\", \"title\": \"Add transient link menu\", \"state\": {\"id\": \"st-todo\", \"name\": \"Todo\", \"type\": \"unstarted\"}}}
           ]
         },
         \"inverseRelations\": {
           \"nodes\": [
             {\"id\": \"rel-2\", \"type\": \"blocks\", \"issue\": {\"id\": \"iss-9\", \"identifier\": \"ENG-9\", \"title\": \"Prerequisite\", \"state\": {\"id\": \"st-todo\", \"name\": \"Todo\", \"type\": \"unstarted\"}}}
           ]
         },
         \"comments\": {
           \"nodes\": [
             {\"id\": \"c-1\", \"body\": \"Looks great!\", \"createdAt\": \"2026-12-08T12:30:00Z\", \"user\": {\"id\": \"u-alex\", \"name\": \"Alex\", \"displayName\": \"alex\"}}
           ]
         }
       }
     }
   }")

(defun linear-test--seed-cache ()
  "Populate cache with fixture bootstrap + project issues and return scope."
  (linear-cache-clear)
  (let* ((boot (car (linear-api--parse-response linear-test--bootstrap-json)))
         (_ (linear-cache-load-bootstrap boot))
         (proj (linear-cache-find-project "Linear Emacs Client"))
         (scope (linear--make-project-scope proj))
         (issues-data (car (linear-api--parse-response linear-test--project-issues-json)))
         (nodes (alist-get 'nodes (alist-get 'issues (alist-get 'project issues-data)))))
    (linear-cache-put-scope-issues scope nodes)
    scope))

;;; API & Auth Tests

(ert-deftest linear-test-auth-header-formatting ()
  (let ((linear-api-key "lin_api_secret123")
        (linear-api-auth-type 'auto))
    (should (equal (linear-api-auth-header) "lin_api_secret123")))
  (let ((linear-api-key "oauth_tok")
        (linear-api-auth-type 'oauth))
    (should (equal (linear-api-auth-header) "Bearer oauth_tok")))
  (let ((linear-api-key (lambda () "  lin_api_from_fn  "))
        (linear-api-auth-type 'api-key))
    (should (equal (linear-api-auth-header) "lin_api_from_fn"))))

(ert-deftest linear-test-graphql-error-parsing ()
  (pcase-let ((`(,data . ,errs)
               (linear-api--parse-response
                "{\"data\": null, \"errors\": [{\"message\": \"Entity not found\"}]}")))
    (should (null data))
    (should (equal errs '("Entity not found"))))
  (pcase-let ((`(,_data . ,errs)
               (linear-api--parse-response
                "{\"errors\":[{\"message\":\"Query too complex\",\"extensions\":{\"userPresentableMessage\":\"The query is too complex.\"}}]}")))
    (should (equal errs '("The query is too complex.")))))

(ert-deftest linear-test-lazy-team-metadata-merge ()
  (linear-cache-clear)
  (linear-cache-load-bootstrap
   (car (linear-api--parse-response
         "{\"data\":{\"viewer\":{\"id\":\"u1\",\"name\":\"Mira\"},\"teams\":{\"nodes\":[{\"id\":\"t1\",\"key\":\"ENG\",\"name\":\"Engineering\"}]},\"projects\":{\"nodes\":[]}}}")))
  (should (null (linear-cache-team-states "t1")))
  (let* ((fetched nil)
         (linear-api-key "lin_api_test")
         (linear-api-transport-function
          (lambda (_payload _headers on-raw _on-error)
            (funcall on-raw
                     "{\"data\":{\"team\":{\"id\":\"t1\",\"key\":\"ENG\",\"name\":\"Engineering\",\"states\":{\"nodes\":[{\"id\":\"s1\",\"name\":\"Todo\",\"type\":\"unstarted\",\"position\":1}]},\"labels\":{\"nodes\":[{\"id\":\"l1\",\"name\":\"bug\"}]},\"members\":{\"nodes\":[{\"id\":\"u1\",\"name\":\"Mira\",\"active\":true}]}}}}"))))
    (linear-cache-ensure-team-metadata '("t1") (lambda () (setq fetched t)))
    (should fetched)
    (should (equal (mapcar (lambda (s) (alist-get 'name s))
                           (linear-cache-team-states "t1"))
                   '("Todo")))
    (should (= (length (linear-cache-team-labels "t1")) 1))
    (should (= (length (linear-cache-team-members "t1")) 1))))

(ert-deftest linear-test-make-vars-null-and-empty-array ()
  (let* ((vars (linear-api--make-vars
                "assigneeId" :null
                "labelIds" []
                "ignored" 'linear-omit
                "priority" 2))
         (json (linear-api--encode-payload "mutation { x }" vars)))
    (should (string-search "\"assigneeId\":null" json))
    (should (string-search "\"labelIds\":[]" json))
    (should (string-search "\"priority\":2" json))
    (should-not (string-search "ignored" json))))

(ert-deftest linear-test-async-transport-and-pagination ()
  (let* ((calls 0)
         (result nil)
         (linear-api-key "lin_api_test")
         (linear-api-transport-function
          (lambda (_payload _headers on-raw _on-error)
            (cl-incf calls)
            (if (= calls 1)
                (funcall on-raw
                         "{\"data\":{\"project\":{\"id\":\"p1\",\"name\":\"P\",\"issues\":{\"pageInfo\":{\"hasNextPage\":true,\"endCursor\":\"cur1\"},\"nodes\":[{\"id\":\"i1\",\"identifier\":\"ENG-1\",\"title\":\"A\"}]}}}}")
              (funcall on-raw
                       "{\"data\":{\"project\":{\"id\":\"p1\",\"name\":\"P\",\"issues\":{\"pageInfo\":{\"hasNextPage\":false,\"endCursor\":null},\"nodes\":[{\"id\":\"i2\",\"identifier\":\"ENG-2\",\"title\":\"B\"}]}}}}")))))
    (linear-api-fetch-project-issues "p1" (lambda (issues) (setq result issues)))
    (should (= calls 2))
    (should (= (length result) 2))
    (should (equal (mapcar (lambda (i) (alist-get 'identifier i)) result)
                   '("ENG-1" "ENG-2")))))

;;; Cache Tests

(ert-deftest linear-test-cache-bootstrap-and-state-order ()
  (linear-test--seed-cache)
  (should (equal (alist-get 'displayName (linear-cache-viewer)) "mira"))
  ;; Active members excludes active: false
  (should (= (length (linear-cache-team-members "team-eng")) 2))
  ;; States ordered: started -> unstarted -> backlog -> completed
  (should (equal (mapcar (lambda (s) (alist-get 'name s))
                         (linear-cache-team-states "team-eng"))
                 '("In Progress" "Todo" "Backlog" "Done"))))

;;; Collapsible List, Folding, Marking & Filtering Tests

(ert-deftest linear-test-list-render-folds-and-marks ()
  (let* ((scope (linear-test--seed-cache))
         (buf (generate-new-buffer "*linear-test-list*")))
    (unwind-protect
        (with-current-buffer buf
          (linear-list-mode)
          (setq linear-list--scope scope)
          (linear-list-render)
          ;; Section order: In Progress, Todo, Done
          (should (equal (linear-list--all-section-keys)
                         '("In Progress" "Todo" "Done")))
          ;; Done (completed) should be collapsed by default
          (should (gethash "Done" linear-list--collapsed))
          (should-not (gethash "In Progress" linear-list--collapsed))
          ;; Toggle In Progress section fold and unfold
          (linear-list--goto-section "In Progress")
          (linear-list-toggle-section)
          (should (gethash "In Progress" linear-list--collapsed))
          (linear-list-toggle-section)
          (should-not (gethash "In Progress" linear-list--collapsed))
          ;; Mark ENG-1 with `*` and flag ENG-2 with `D`
          (should (linear-list--goto-issue "iss-1"))
          (linear-list-mark)
          (should (equal (linear-list-marked-issue-ids ?*) '("iss-1")))
          (should (linear-list--goto-issue "iss-2"))
          (linear-list-flag-delete)
          (should (equal (linear-list-marked-issue-ids ?D) '("iss-2")))
          ;; Dired target rule: marked issues take precedence over point
          (should (equal (mapcar (lambda (i) (alist-get 'id i))
                                 (linear-list-target-issues))
                         '("iss-1")))
          ;; Unmark all clears both `*` and `D`
          (linear-list-unmark-all)
          (should (null (linear-list-marked-issue-ids ?*)))
          (should (null (linear-list-marked-issue-ids ?D))))
      (kill-buffer buf))))

(ert-deftest linear-test-list-filter-by-me-and-query ()
  (let* ((scope (linear-test--seed-cache))
         (buf (generate-new-buffer "*linear-test-filter*")))
    (unwind-protect
        (with-current-buffer buf
          (linear-list-mode)
          (setq linear-list--scope scope
                linear-list--filter '(:assignee me))
          (linear-list-render)
          (should (linear-list--goto-issue "iss-1"))
          (should-not (linear-list--goto-issue "iss-2"))
          (setq linear-list--filter '(:query "transient"))
          (linear-list-render)
          (should (linear-list--goto-issue "iss-2"))
          (should-not (linear-list--goto-issue "iss-1")))
      (kill-buffer buf))))

;;; Issue Detail & Relations Tests

(ert-deftest linear-test-issue-detail-render-and-relations ()
  (linear-test--seed-cache)
  (let* ((detail-data (car (linear-api--parse-response linear-test--issue-detail-json)))
         (issue (alist-get 'issue detail-data))
         (buf (generate-new-buffer "*linear-test-detail*")))
    (linear-cache-put-issue issue)
    (unwind-protect
        (with-current-buffer buf
          (linear-issue-mode)
          (setq linear-issue--id "iss-1")
          (linear-issue-render)
          (let ((txt (buffer-string)))
            (should (string-search "ENG-1" txt))
            (should (string-search "Build collapsible status groups" txt))
            (should (string-search "Parent:" txt))
            (should (string-search "Blocks:" txt))
            (should (string-search "ENG-2" txt))
            (should (string-search "Blocked by:" txt))
            (should (string-search "ENG-9" txt))
            (should (string-search "Looks great!" txt))))
      (kill-buffer buf))))

;;; Edit & Transient Payload Tests

(ert-deftest linear-test-edit-parse-title-and-body ()
  (pcase-let ((`(,title . ,body)
               (linear-edit-parse-title-and-body "Fix bug\n\nLine 1\nLine 2\n")))
    (should (equal title "Fix bug"))
    (should (equal body "Line 1\nLine 2")))
  (pcase-let ((`(,title . ,body)
               (linear-edit-parse-title-and-body "\n  Title only  \n\n")))
    (should (equal title "Title only"))
    (should (null body))))

(ert-deftest linear-test-create-input-builder ()
  (let* ((scope (linear-test--seed-cache))
         (buf (generate-new-buffer "*linear-test-create*")))
    (unwind-protect
        (with-current-buffer buf
          (linear-list-mode)
          (setq linear-list--scope scope)
          (let ((input (linear-transient--build-create-input
                        '("--priority=Urgent" "--state=Todo" "--assignee=@me" "--labels=bug,ux"))))
            (should (equal (gethash "teamId" input) "team-eng"))
            (should (equal (gethash "projectId" input) "proj-emacs"))
            (should (equal (gethash "stateId" input) "st-todo"))
            (should (equal (gethash "priority" input) 1))
            (should (equal (gethash "assigneeId" input) "u-mira"))
            (should (equal (gethash "labelIds" input) ["lbl-bug" "lbl-ux"]))))
      (kill-buffer buf))))

(ert-deftest linear-test-link-marked-to-point-resolution ()
  (let* ((scope (linear-test--seed-cache))
         (buf (generate-new-buffer "*linear-test-link*")))
    (unwind-protect
        (with-current-buffer buf
          (linear-list-mode)
          (setq linear-list--scope scope)
          (linear-list-render)
          ;; Mark ENG-1, move point to ENG-2
          (linear-list--goto-issue "iss-1")
          (linear-list-mark)
          (linear-list--goto-issue "iss-2")
          (pcase-let ((`(,sources . ,target) (linear-link--resolve-endpoints)))
            (should (equal (mapcar (lambda (i) (alist-get 'id i)) sources) '("iss-1")))
            (should (equal (alist-get 'id target) "iss-2"))))
      (kill-buffer buf))))

(ert-deftest linear-test-link-blocks-vs-blocked-by-direction ()
  (let* ((scope (linear-test--seed-cache))
         (buf (generate-new-buffer "*linear-test-link-dir*"))
         (captured nil)
         (linear-api-key "lin_api_test")
         (linear-api-transport-function
          (lambda (payload _headers on-raw _on-error)
            (push (json-parse-string payload :object-type 'alist) captured)
            (funcall on-raw "{\"data\":{\"issueRelationCreate\":{\"success\":true,\"issueRelation\":{\"id\":\"r1\",\"type\":\"blocks\"}}}}"))))
    (unwind-protect
        (with-current-buffer buf
          (linear-list-mode)
          (setq linear-list--scope scope)
          (linear-list-render)
          ;; Mark ENG-1 (source), point on ENG-2 (target)
          (linear-list--goto-issue "iss-1")
          (linear-list-mark)
          (linear-list--goto-issue "iss-2")
          ;; "blocks": iss-1 blocks iss-2
          (linear-link-blocks)
          (let ((input (alist-get 'input (alist-get 'variables (car captured)))))
            (should (equal (alist-get 'issueId input) "iss-1"))
            (should (equal (alist-get 'relatedIssueId input) "iss-2"))
            (should (equal (alist-get 'type input) "blocks")))
          ;; "blocked by": iss-2 blocks iss-1
          (linear-link-blocked-by)
          (let ((input (alist-get 'input (alist-get 'variables (car captured)))))
            (should (equal (alist-get 'issueId input) "iss-2"))
            (should (equal (alist-get 'relatedIssueId input) "iss-1"))
            (should (equal (alist-get 'type input) "blocks"))))
      (kill-buffer buf))))

(ert-deftest linear-test-soft-delete-execute-flagged ()
  (let* ((scope (linear-test--seed-cache))
         (buf (generate-new-buffer "*linear-test-archive*"))
         (archived-ids nil)
         (linear-api-key "lin_api_test")
         (linear-api-transport-function
          (lambda (payload _headers on-raw _on-error)
            (let* ((req (json-parse-string payload :object-type 'alist))
                   (id (alist-get 'id (alist-get 'variables req))))
              (should (string-search "issueArchive" (alist-get 'query req)))
              (push id archived-ids)
              (funcall on-raw "{\"data\":{\"issueArchive\":{\"success\":true}}}")))))
    (unwind-protect
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
          (with-current-buffer buf
            (linear-list-mode)
            (setq linear-list--scope scope)
            (linear-list-render)
            (linear-list--goto-issue "iss-2")
            (linear-list-flag-delete)
            (linear-list-execute-flagged)
            (should (equal archived-ids '("iss-2")))
            (should-not (linear-cache-get-issue "iss-2"))
            (should-not (linear-list--goto-issue "iss-2"))
            (should (linear-list--goto-issue "iss-1"))))
      (kill-buffer buf))))

(ert-deftest linear-test-evil-setup-with-mocked-evil ()
  (let ((initial-states nil)
        (bound-keys nil))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feat &optional _sub) (eq feat 'evil)))
              ((symbol-function 'evil-set-initial-state)
               (lambda (mode state) (push (cons mode state) initial-states)))
              ((symbol-function 'evil-define-key*)
               (lambda (state _map &rest kvs)
                 (push (cons state (/ (length kvs) 2)) bound-keys))))
      (linear-evil-setup)
      (should (equal (alist-get 'linear-list-mode initial-states) 'normal))
      (should (equal (alist-get 'linear-issue-mode initial-states) 'normal))
      (should (assq 'normal bound-keys))
      (should (assq 'visual bound-keys)))))

(ert-deftest linear-test-empty-scope-render-then-load ()
  (linear-cache-clear)
  (let* ((boot (car (linear-api--parse-response linear-test--bootstrap-json)))
         (_ (linear-cache-load-bootstrap boot))
         (proj (linear-cache-find-project "Linear Emacs Client"))
         (scope (linear--make-project-scope proj))
         (buf (generate-new-buffer "*linear-test-empty*")))
    (unwind-protect
        (with-current-buffer buf
          (linear-list-mode)
          (setq linear-list--scope scope)
          ;; Render while scope has 0 issues (before async fetch returns)
          (linear-list-render)
          (should-not linear-list--initialized-folds)
          (should (string-search "No issues in this scope" (buffer-string)))
          ;; Now populate issues and re-render: default folds must still apply
          (let* ((issues-data (car (linear-api--parse-response linear-test--project-issues-json)))
                 (nodes (alist-get 'nodes (alist-get 'issues (alist-get 'project issues-data)))))
            (linear-cache-put-scope-issues scope nodes)
            (linear-list-render)
            (should linear-list--initialized-folds)
            (should (gethash "Done" linear-list--collapsed))))
      (kill-buffer buf))))

(ert-deftest linear-test-share-copy-link-and-agent-context ()
  (let* ((scope (linear-test--seed-cache))
         (buf (generate-new-buffer "*linear-test-share*"))
         (fetch-count 0)
         (linear-api-key "lin_api_test")
         (linear-api-transport-function
          (lambda (_payload _headers on-raw _on-error)
            (cl-incf fetch-count)
            (funcall on-raw linear-test--issue-detail-json))))
    (unwind-protect
        (with-current-buffer buf
          (linear-list-mode)
          (setq linear-list--scope scope)
          (linear-list-render)
          (linear-list--goto-issue "iss-1")
          ;; Copy link
          (linear-share-copy-link)
          (should (equal (current-kill 0 t) "https://linear.app/test/issue/ENG-1"))
          ;; Copy Markdown link
          (linear-share-copy-markdown-link)
          (should (equal (current-kill 0 t)
                         "[ENG-1: Build collapsible status groups](https://linear.app/test/issue/ENG-1)"))
          ;; Copy identifier
          (linear-share-copy-identifier)
          (should (equal (current-kill 0 t) "ENG-1"))
          ;; Copy agent context from summary-only list item -> fetches full detail once
          (linear-share-copy-agent-context nil)
          (should (= fetch-count 1))
          (let ((ctx (current-kill 0 t)))
            (should (string-search "# ENG-1: Build collapsible status groups" ctx))
            (should (string-search "- **URL:** https://linear.app/test/issue/ENG-1" ctx))
            (should (string-search "- **State:** In Progress" ctx))
            (should (string-search "- **Parent:** ENG-0 (Epic)" ctx))
            (should (string-search "Blocks: ENG-2" ctx))
            (should (string-search "Blocked by: ENG-9" ctx))
            (should (string-search "## Description" ctx))
            (should (string-search "Supports **TAB**" ctx))
            (should (string-search "## Comments" ctx))
            (should (string-search "Looks great!" ctx)))
          ;; Second call uses cached full detail without re-fetching, and respects --no-comments
          (linear-share-copy-agent-context '("--no-comments"))
          (should (= fetch-count 1))
          (let ((ctx (current-kill 0 t)))
            (should (string-search "## Description" ctx))
            (should-not (string-search "## Comments" ctx))))
      (kill-buffer buf))))

(ert-deftest linear-test-info-registration-and-open ()
  (should (stringp linear--doc-dir))
  (should (file-directory-p linear--doc-dir))
  (should (member linear--doc-dir Info-additional-directory-list))
  (save-window-excursion
    (linear-info)
    (should (equal Info-current-node "Top"))
    (should (string-suffix-p "/doc/linear" Info-current-file))))

(ert-deftest linear-test-oauth-pkce-and-url ()
  ;; Random verifier and state generators work on character device /dev/urandom
  (let ((gen-ver (linear-oauth-generate-verifier))
        (gen-state (linear-oauth-generate-state)))
    (should (= (length gen-ver) 43))
    (should (= (length gen-state) 32))
    (should-not (equal gen-ver (linear-oauth-generate-verifier))))
  ;; RFC 7636 Appendix B official S256 test vector
  (let* ((verifier "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk")
         (challenge (linear-oauth-pkce-challenge verifier)))
    (should (equal challenge "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"))
    (let ((url (linear-oauth-build-authorize-url
                "cid-123" "http://localhost:8765/callback"
                "read,write" "state-xyz" challenge)))
      (should (string-prefix-p "https://linear.app/oauth/authorize?" url))
      (should (string-search "client_id=cid-123" url))
      (should (string-search "response_type=code" url))
      (should (string-search "scope=read%2Cwrite" url))
      (should (string-search "state=state-xyz" url))
      (should (string-search "code_challenge_method=S256" url))
      (should (string-search (concat "code_challenge=" challenge) url)))))

(ert-deftest linear-test-oauth-parse-callback-input ()
  ;; Full redirect URLs (with and without path/slash)
  (should (equal (linear-oauth-parse-callback-input
                  "http://localhost?code=abc_123&state=st1" "st1")
                 "abc_123"))
  (should (equal (linear-oauth-parse-callback-input
                  "http://localhost/?code=abc_123&state=st1" "st1")
                 "abc_123"))
  (should (equal (linear-oauth-parse-callback-input
                  "http://localhost:8765/callback?code=abc_123&state=st1" "st1")
                 "abc_123"))
  ;; Raw query string
  (should (equal (linear-oauth-parse-callback-input
                  "code=def_456&state=st2" "st2")
                 "def_456"))
  ;; Bare authorization code (with surrounding whitespace/quotes)
  (should (equal (linear-oauth-parse-callback-input "  \"raw_code_789\"  " "st3")
                 "raw_code_789"))
  ;; State mismatch must error
  (should-error (linear-oauth-parse-callback-input
                 "http://localhost:8765/callback?code=abc&state=wrong" "expected"))
  ;; OAuth error parameter must error
  (should-error (linear-oauth-parse-callback-input
                 "http://localhost:8765/callback?error=access_denied&error_description=User+denied"
                 "st1")))

(ert-deftest linear-test-oauth-exchange-refresh-and-graphql ()
  (let* ((tmp-file (make-temp-file "linear-oauth-test-" nil ".authinfo"))
         (linear-oauth-authinfo-file tmp-file)
         (linear-oauth--token nil)
         (linear-oauth--token-loaded nil)
         (linear-oauth--persist t)
         (linear-oauth--refresh-waiters nil)
         (linear-oauth-client-id "cid-test")
         (linear-oauth-client-secret nil)
         (linear-api-key nil)
         (requests nil)
         (gql-result nil)
         (linear-api-http-transport-function
          (lambda (url payload headers on-raw _on-error)
            (push (list :url url :payload payload :headers headers) requests)
            (cond
             ((and (equal url linear-oauth-token-url)
                   (string-search "grant_type=authorization_code" payload))
              (funcall on-raw
                       "{\"access_token\":\"acc-1\",\"token_type\":\"Bearer\",\"expires_in\":10,\"refresh_token\":\"ref-1\",\"scope\":[\"read\",\"write\"]}"))
             ((and (equal url linear-oauth-token-url)
                   (string-search "grant_type=refresh_token" payload))
              (should (string-search "refresh_token=ref-1" payload))
              (funcall on-raw
                       "{\"access_token\":\"acc-2\",\"token_type\":\"Bearer\",\"expires_in\":3600,\"refresh_token\":\"ref-2\"}"))
             ((equal url linear-api-endpoint)
              (should (equal (cdr (assoc "Authorization" headers)) "Bearer acc-2"))
              (funcall on-raw "{\"data\":{\"viewer\":{\"id\":\"u1\"}}}"))))))
    (unwind-protect
        (progn
          ;; 1. Exchange code -> persists acc-1 & ref-1
          (linear-oauth-exchange-code
           "code-abc" "cid-test" "http://localhost:8765/callback" "ver-1")
          (should (equal (linear-oauth-access-token) "acc-1"))
          (should (equal (linear-api-auth-header) "Bearer acc-1"))
          ;; 2. Token has expires_in=10 (within 60s skew) -> GraphQL request auto-refreshes first!
          (linear-api-request "query { viewer { id } }" nil
                              (lambda (data) (setq gql-result data)))
          (should (equal (alist-get 'id (alist-get 'viewer gql-result)) "u1"))
          ;; Rotated refresh_token ref-2 must be persisted immediately
          (should (equal (linear-oauth-access-token) "acc-2"))
          (should (equal (alist-get 'refresh_token (linear-oauth-token)) "ref-2"))
          ;; Verify reload from disk returns rotated token
          (setq linear-oauth--token nil
                linear-oauth--token-loaded nil)
          (should (equal (linear-oauth-access-token) "acc-2"))
          (should (equal (alist-get 'refresh_token (linear-oauth-token)) "ref-2")))
      (when (file-exists-p tmp-file)
        (delete-file tmp-file)))))

(ert-deftest linear-test-oauth-authinfo-storage ()
  (let* ((tmp-file (make-temp-file "linear-oauth-test-" nil ".authinfo"))
         (linear-oauth-authinfo-file tmp-file)
         (linear-oauth--token nil)
         (linear-oauth--token-loaded nil)
         (linear-oauth--persist t)
         (other "machine example.com login me password \"p w\"\n")
         (tok '((access_token . "acc-1") (token_type . "Bearer")
                (refresh_token . "ref-1") (scope "read" "write")
                (expires_in . 3600) (expires_at . 1800000000)
                (obtained_at . 1799996400) (client_id . "cid-1")))
         (read-file (lambda ()
                      (with-temp-buffer
                        (insert-file-contents tmp-file)
                        (buffer-string)))))
    (unwind-protect
        (progn
          (with-temp-file tmp-file (insert other))
          (set-file-modes tmp-file #o644)
          ;; Saving appends one entry and keeps the existing one
          (linear-oauth--save-token tok)
          (should (string-prefix-p other (funcall read-file)))
          (should (= (file-modes tmp-file) #o600))
          (should (= 2 (length (split-string (funcall read-file) "login oauth"))))
          ;; Reloading round-trips every field
          (setq linear-oauth--token nil linear-oauth--token-loaded nil
                linear-oauth--persist nil)
          (should (equal (linear-oauth-token) tok))
          (should linear-oauth--persist)
          ;; A rotated token replaces the entry instead of adding one
          (linear-oauth--save-token
           (cons '(access_token . "acc-2") (cdr tok)))
          (let ((contents (funcall read-file)))
            (should (string-search "password acc-2" contents))
            (should-not (string-search "acc-1" contents)))
          ;; Logout removes only the OAuth entry
          (linear-oauth-clear-token)
          (should (equal (funcall read-file) other))
          (should-not linear-oauth--persist)
          ;; Not persisting never creates the file
          (delete-file tmp-file)
          (linear-oauth--save-token tok)
          (should-not (file-exists-p tmp-file)))
      (when (file-exists-p tmp-file)
        (delete-file tmp-file)))))

(ert-deftest linear-test-refresh-keybindings ()
  ;; Emacs keymaps use `r' on both views
  (should (eq (lookup-key linear-list-mode-map (kbd "r")) #'linear-list-refresh))
  (should (eq (lookup-key linear-issue-mode-map (kbd "r")) #'linear-issue-refresh))
  ;; Evil normal-state setup uses `r' on both views
  (let ((evil-bindings nil))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feat &optional _sub) (eq feat 'evil)))
              ((symbol-function 'evil-set-initial-state) #'ignore)
              ((symbol-function 'evil-define-key*)
               (lambda (state map &rest kvs)
                 (while kvs
                   (push (list state map (pop kvs) (pop kvs)) evil-bindings)))))
      (linear-evil-setup)
      (should (member (list 'normal linear-list-mode-map (kbd "r") #'linear-list-refresh)
                      evil-bindings))
      (should (member (list 'normal linear-issue-mode-map (kbd "r") #'linear-issue-refresh)
                      evil-bindings))
      (should-not (member (list 'normal linear-list-mode-map (kbd "gr") #'linear-list-refresh)
                          evil-bindings))
      (should-not (member (list 'normal linear-issue-mode-map (kbd "gr") #'linear-issue-refresh)
                          evil-bindings))))
  ;; Context-aware `linear-refresh' dispatches to the active view
  (let ((called nil))
    (cl-letf (((symbol-function 'linear-list-refresh)
               (lambda (&optional force) (setq called (list 'list force))))
              ((symbol-function 'linear-issue-refresh)
               (lambda () (setq called 'issue))))
      (with-temp-buffer
        (linear-list-mode)
        (linear-refresh t)
        (should (equal called '(list t))))
      (with-temp-buffer
        (linear-issue-mode)
        (linear-refresh)
        (should (eq called 'issue))))))

(provide 'linear-test)
;;; linear-test.el ends here
