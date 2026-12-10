;;; linear-api.el --- GraphQL API client for linear.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: linear.el contributors
;; Keywords: tools, outlines
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Async and sync GraphQL client for Linear (https://api.linear.app/graphql).
;; Uses `curl' via `make-process' for reliable, non-blocking HTTP on all
;; platforms.  `curl' is a required external dependency.

;;; Code:

(require 'auth-source)
(require 'cl-lib)
(require 'json)
(require 'subr-x)

(defgroup linear nil
  "Emacs client for Linear."
  :group 'tools
  :prefix "linear-")

(defcustom linear-api-endpoint "https://api.linear.app/graphql"
  "GraphQL endpoint URL for Linear."
  :type 'string
  :group 'linear)

(defcustom linear-api-key nil
  "Linear API key or a 0-argument function returning one.
When nil, `linear-api-get-key' falls back to `auth-source'
\(host \"api.linear.app\", user \"apikey\") and then the
LINEAR_API_KEY environment variable."
  :type '(choice (const :tag "Use auth-source / env" nil)
                 (string :tag "API Key")
                 (function :tag "Function returning key"))
  :group 'linear)

(defcustom linear-api-auth-type 'auto
  "How to format the Authorization header.
`auto' sends the key verbatim unless it already starts with \"Bearer \".
`api-key' always sends the raw Personal API Key.
`oauth' prepends \"Bearer \" if not already present."
  :type '(choice (const :tag "Auto" auto)
                 (const :tag "Personal API Key" api-key)
                 (const :tag "OAuth Bearer Token" oauth))
  :group 'linear)

(defcustom linear-api-curl-program (executable-find "curl")
  "Path to the `curl' executable used for HTTP transport.
`curl' is required; requests signal a `user-error' when this is nil."
  :type '(choice (const :tag "Not found" nil)
                 (file :tag "curl executable"))
  :group 'linear)

(defcustom linear-api-timeout 30
  "HTTP request timeout in seconds."
  :type 'integer
  :group 'linear)

(defcustom linear-api-page-size 50
  "Number of issues requested per GraphQL page."
  :type 'integer
  :group 'linear)

(defvar linear-api--in-flight 0
  "Count of currently running async Linear API requests.")

(defvar linear-api-request-hook nil
  "Hook run whenever the count of in-flight API requests changes.")

(declare-function linear-oauth-token "linear-oauth" ())
(declare-function linear-oauth-access-token "linear-oauth" ())
(declare-function linear-oauth-token-expired-p "linear-oauth" (&optional token skew-seconds))
(declare-function linear-oauth-refresh-token "linear-oauth" (callback &optional error-callback))

(defvar linear-api-http-transport-function nil
  "Optional low-level HTTP POST transport override for testing.
When non-nil, called as (FUNC URL PAYLOAD HEADERS ON-RAW ON-ERROR).")

(defvar linear-api-transport-function nil
  "Optional GraphQL transport override for testing.
When non-nil, called as (FUNC PAYLOAD HEADERS CALLBACK ERROR-CALLBACK)
where PAYLOAD is a JSON string, HEADERS is an alist of (NAME . VALUE),
CALLBACK receives the raw JSON response string, and ERROR-CALLBACK receives
an error message string.")

;;; Authentication

(defun linear-api--using-oauth-p ()
  "Return non-nil when authentication is provided by stored OAuth tokens."
  (and (not (functionp linear-api-key))
       (not (and (stringp linear-api-key) (not (string-empty-p linear-api-key))))
       (fboundp 'linear-oauth-access-token)
       (linear-oauth-access-token)
       t))

(defun linear-api-get-key ()
  "Resolve and return the Linear API key or OAuth access token, or signal error."
  (let ((key
         (cond
          ((functionp linear-api-key) (funcall linear-api-key))
          ((and (stringp linear-api-key) (not (string-empty-p linear-api-key)))
           linear-api-key)
          ((and (fboundp 'linear-oauth-access-token)
                (linear-oauth-access-token))
           (linear-oauth-access-token))
          (t
           (or (linear-api--auth-source-key)
               (let ((env (getenv "LINEAR_API_KEY")))
                 (and env (not (string-empty-p env)) env)))))))
    (unless (and (stringp key) (not (string-empty-p (string-trim key))))
      (user-error "Linear auth not configured.  Run M-x linear-login, set `linear-api-key', add api.linear.app to auth-source, or set LINEAR_API_KEY"))
    (string-trim key)))

(defun linear-api--auth-source-key ()
  "Look up Linear API key via `auth-source'."
  (when-let* ((found (car (auth-source-search
                           :host "api.linear.app"
                           :user "apikey"
                           :max 1)))
              (secret (plist-get found :secret)))
    (if (functionp secret) (funcall secret) secret)))

(defun linear-api-auth-header (&optional key)
  "Format the Authorization header value for KEY."
  (let* ((using-oauth (and (null key) (linear-api--using-oauth-p)))
         (k (or key (linear-api-get-key))))
    (cond
     ((or using-oauth (eq linear-api-auth-type 'oauth))
      (if (string-prefix-p "Bearer " k) k (concat "Bearer " k)))
     ((eq linear-api-auth-type 'api-key)
      (string-remove-prefix "Bearer " k))
     (t k))))

;;; JSON & Payload Helpers

(defun linear-api--encode-payload (query &optional variables)
  "Encode GraphQL QUERY and optional VARIABLES alist/hash-table as JSON."
  (let ((obj (make-hash-table :test #'equal)))
    (puthash "query" query obj)
    (when variables
      (puthash "variables" variables obj))
    (encode-coding-string (json-serialize obj) 'utf-8)))

(defun linear-api--parse-response (body)
  "Parse JSON response BODY into an alist with symbol keys.
Returns (DATA . ERRORS) where ERRORS is nil on success or a list of
error message strings."
  (let* ((decoded (if (multibyte-string-p body)
                      body
                    (decode-coding-string body 'utf-8)))
         (parsed (condition-case err
                     (json-parse-string decoded
                                        :object-type 'alist
                                        :array-type 'list
                                        :null-object nil
                                        :false-object nil)
                   (error
                    (signal 'linear-api-parse-error
                            (list (format "Invalid JSON from Linear: %s"
                                          (error-message-string err)))))))
         (errors (alist-get 'errors parsed))
         (data (alist-get 'data parsed)))
    (cons data
          (when errors
            (mapcar (lambda (e)
                      (or (alist-get 'userPresentableMessage (alist-get 'extensions e))
                          (alist-get 'message e)
                          (format "%S" e)))
                    errors)))))

(define-error 'linear-api-error "Linear API error")
(define-error 'linear-api-parse-error "Linear API JSON parse error" 'linear-api-error)

(defun linear-api--bump-in-flight (delta)
  "Adjust `linear-api--in-flight' by DELTA and run hooks."
  (setq linear-api--in-flight (max 0 (+ linear-api--in-flight delta)))
  (run-hooks 'linear-api-request-hook)
  (force-mode-line-update t))

;;; Transport Layer

(defun linear-api-http-post (url payload headers on-raw on-error)
  "Send an async HTTP POST to URL with PAYLOAD and HEADERS.
Calls ON-RAW with response body string on 2xx, or ON-ERROR with error string."
  (cond
   (linear-api-http-transport-function
    (funcall linear-api-http-transport-function url payload headers on-raw on-error))
   ((and linear-api-transport-function (equal url linear-api-endpoint))
    (funcall linear-api-transport-function payload headers on-raw on-error))
   (linear-api-curl-program
    (linear-api--curl-request url payload headers on-raw on-error))
   (t
    (user-error "linear.el requires `curl'; install it or set `linear-api-curl-program'"))))

(defun linear-api--dispatch-graphql (query variables callback on-error &optional retried)
  "Send GraphQL QUERY and VARIABLES using current auth header.
When RETRIED is nil and an OAuth token gets HTTP 401, refreshes and retries."
  (let* ((auth (linear-api-auth-header))
         (headers `(("Content-Type" . "application/json")
                    ("Authorization" . ,auth)))
         (payload (linear-api--encode-payload query variables))
         (on-raw (lambda (raw-body)
                   (let ((parsed nil)
                         (parse-err nil))
                     (condition-case err
                         (setq parsed (linear-api--parse-response raw-body))
                       (error
                        (setq parse-err (error-message-string err))))
                     (cond
                      (parse-err
                       (funcall on-error parse-err))
                      ((cdr parsed)
                       (funcall on-error (string-join (cdr parsed) "; ")))
                      (callback
                       (funcall callback (car parsed)))))))
         (handle-error
          (lambda (msg)
            (if (and (not retried)
                     (string-prefix-p "HTTP 401" msg)
                     (linear-api--using-oauth-p)
                     (alist-get 'refresh_token (linear-oauth-token)))
                (linear-oauth-refresh-token
                 (lambda (_tok)
                   (linear-api--dispatch-graphql query variables callback on-error t))
                 on-error)
              (funcall on-error msg)))))
    (linear-api-http-post linear-api-endpoint payload headers on-raw handle-error)))

(defun linear-api-request (query &optional variables callback error-callback)
  "Execute GraphQL QUERY with VARIABLES asynchronously.
CALLBACK is called with the parsed `data' alist on success.
ERROR-CALLBACK (optional) is called with an error string on failure;
when omitted, errors are reported via `message'.
Proactively refreshes expired OAuth tokens when a refresh token is stored."
  (let ((on-error (or error-callback
                      (lambda (msg)
                        (message "Linear API error: %s" msg)))))
    (if (and (linear-api--using-oauth-p)
             (fboundp 'linear-oauth-token-expired-p)
             (linear-oauth-token-expired-p)
             (alist-get 'refresh_token (linear-oauth-token)))
        (linear-oauth-refresh-token
         (lambda (_tok)
           (linear-api--dispatch-graphql query variables callback on-error t))
         on-error)
      (linear-api--dispatch-graphql query variables callback on-error nil))))

(defun linear-api--curl-request (url payload headers on-raw on-error)
  "Send HTTP POST to URL with PAYLOAD and HEADERS via async `curl'."
  (let* ((buf (generate-new-buffer " *linear-curl*"))
         (stderr-buf (generate-new-buffer " *linear-curl-err*"))
         (args (append
                (list "--silent" "--show-error"
                      "--max-time" (number-to-string linear-api-timeout)
                      "--write-out" "\n%{http_code}"
                      "-X" "POST"
                      url)
                (cl-loop for (k . v) in headers
                         append (list "-H" (format "%s: %s" k v)))
                (list "--data-binary" "@-")))
         (proc nil))
    (linear-api--bump-in-flight 1)
    (setq proc
          (make-process
           :name "linear-curl"
           :buffer buf
           :stderr stderr-buf
           :command (cons linear-api-curl-program args)
           :coding 'binary
           :connection-type 'pipe
           :sentinel
           (lambda (p _event)
             (unless (process-live-p p)
               (linear-api--bump-in-flight -1)
               (let ((exit-code (process-exit-status p))
                     (raw (when (buffer-live-p buf)
                            (with-current-buffer buf (buffer-string))))
                     (err-out (when (buffer-live-p stderr-buf)
                                (with-current-buffer stderr-buf
                                  (string-trim (buffer-string))))))
                 (when (buffer-live-p buf) (kill-buffer buf))
                 (when (buffer-live-p stderr-buf) (kill-buffer stderr-buf))
                 (if (not (zerop exit-code))
                     (funcall on-error
                              (if (string-empty-p err-out)
                                  (format "curl failed with exit code %d" exit-code)
                                err-out))
                   (let* ((trimmed (string-trim-right raw))
                          (last-nl (cl-position ?\n trimmed :from-end t))
                          (status-str (if last-nl
                                          (substring trimmed (1+ last-nl))
                                        trimmed))
                          (body (if last-nl (substring trimmed 0 last-nl) ""))
                          (status (string-to-number status-str)))
                     (if (and (>= status 200) (< status 300))
                         (funcall on-raw body)
                       (let ((gql-err (condition-case nil
                                          (cdr (linear-api--parse-response body))
                                        (error nil))))
                         (funcall on-error
                                  (if gql-err
                                      (format "HTTP %d: %s" status (string-join gql-err "; "))
                                    (format "HTTP %d: %s" status
                                            (truncate-string-to-width
                                             (string-trim body) 400 nil nil "...")))))))))))))
    (process-send-string proc payload)
    (process-send-eof proc)
    proc))

;;; GraphQL Fragments & Queries

(defconst linear-api--issue-summary-fields
  "id
   identifier
   number
   title
   priority
   priorityLabel
   url
   createdAt
   updatedAt
   archivedAt
   estimate
   dueDate
   state { id name type color position }
   assignee { id name displayName email }
   team { id key name }
   project { id name }
   labels(first: 10) { nodes { id name color } }
   parent { id identifier title }"
  "GraphQL fields fetched for issue list items.")

(defconst linear-api--issue-detail-fields
  (concat
   linear-api--issue-summary-fields
   "\n   description
   cycle { id name number }
   parent { id identifier title state { id name type color } }
   children(first: 30) {
     nodes {
       id identifier title priority
       state { id name type color }
       assignee { id name displayName }
     }
   }
   relations(first: 30) {
     nodes {
       id type
       relatedIssue {
         id identifier title
         state { id name type color }
       }
     }
   }
   inverseRelations(first: 30) {
     nodes {
       id type
       issue {
         id identifier title
         state { id name type color }
       }
     }
   }
   comments(first: 50) {
     nodes {
       id body createdAt updatedAt
       user { id name displayName }
     }
   }")
  "GraphQL fields fetched for a full issue detail buffer.")

(defconst linear-api--query-bootstrap
  "query LinearBootstrap {
     viewer { id name displayName email }
     teams(first: 50) {
       nodes { id key name }
     }
     projects(first: 100) {
       nodes {
         id name slugId state
         teams(first: 10) { nodes { id key name } }
       }
     }
   }"
  "Low-complexity GraphQL query to load viewer, teams, and projects.")

(defconst linear-api--query-team-metadata
  "query TeamMetadata($teamId: String!) {
     team(id: $teamId) {
       id key name
       states(first: 50) {
         nodes { id name type color position }
       }
       labels(first: 100) {
         nodes { id name color }
       }
       members(first: 100) {
         nodes { id name displayName email active }
       }
     }
   }"
  "GraphQL query to load states, labels, and members for a single team.")

(defconst linear-api--query-project-issues
  (format
   "query ProjectIssues($projectId: String!, $first: Int!, $after: String) {
      project(id: $projectId) {
        id name
        issues(first: $first, after: $after) {
          pageInfo { hasNextPage endCursor }
          nodes { %s }
        }
      }
    }"
   linear-api--issue-summary-fields)
  "GraphQL query to load paginated issues for a project.")

(defconst linear-api--query-team-issues
  (format
   "query TeamIssues($teamId: String!, $first: Int!, $after: String) {
      team(id: $teamId) {
        id key name
        issues(first: $first, after: $after) {
          pageInfo { hasNextPage endCursor }
          nodes { %s }
        }
      }
    }"
   linear-api--issue-summary-fields)
  "GraphQL query to load paginated issues for a team.")

(defconst linear-api--query-issue-detail
  (format
   "query IssueDetail($id: String!) {
      issue(id: $id) { %s }
    }"
   linear-api--issue-detail-fields)
  "GraphQL query to load a single issue with description, relations, and comments.")

;;; Mutations

(defconst linear-api--mutation-issue-create
  (format
   "mutation IssueCreate($input: IssueCreateInput!) {
      issueCreate(input: $input) {
        success
        issue { %s }
      }
    }"
   linear-api--issue-detail-fields)
  "GraphQL mutation to create an issue.")

(defconst linear-api--mutation-issue-update
  (format
   "mutation IssueUpdate($id: String!, $input: IssueUpdateInput!) {
      issueUpdate(id: $id, input: $input) {
        success
        issue { %s }
      }
    }"
   linear-api--issue-detail-fields)
  "GraphQL mutation to update an issue.")

(defconst linear-api--mutation-issue-archive
  "mutation IssueArchive($id: String!) {
     issueArchive(id: $id) { success }
   }"
  "GraphQL mutation to soft-delete (archive) an issue.")

(defconst linear-api--mutation-issue-unarchive
  "mutation IssueUnarchive($id: String!) {
     issueUnarchive(id: $id) { success }
   }"
  "GraphQL mutation to restore an archived issue.")

(defconst linear-api--mutation-issue-delete
  "mutation IssueDelete($id: String!) {
     issueDelete(id: $id) { success }
   }"
  "GraphQL mutation to permanently delete an issue.")

(defconst linear-api--mutation-comment-create
  "mutation CommentCreate($input: CommentCreateInput!) {
     commentCreate(input: $input) {
       success
       comment {
         id body createdAt updatedAt
         user { id name displayName }
       }
     }
   }"
  "GraphQL mutation to create a comment on an issue.")

(defconst linear-api--mutation-comment-update
  "mutation CommentUpdate($id: String!, $input: CommentUpdateInput!) {
     commentUpdate(id: $id, input: $input) {
       success
       comment {
         id body createdAt updatedAt
         user { id name displayName }
       }
     }
   }"
  "GraphQL mutation to update a comment.")

(defconst linear-api--mutation-comment-delete
  "mutation CommentDelete($id: String!) {
     commentDelete(id: $id) { success }
   }"
  "GraphQL mutation to delete a comment.")

(defconst linear-api--mutation-relation-create
  "mutation IssueRelationCreate($input: IssueRelationCreateInput!) {
     issueRelationCreate(input: $input) {
       success
       issueRelation {
         id type
         issue { id identifier title }
         relatedIssue { id identifier title }
       }
     }
   }"
  "GraphQL mutation to create a relation between two issues.")

(defconst linear-api--mutation-relation-delete
  "mutation IssueRelationDelete($id: String!) {
     issueRelationDelete(id: $id) { success }
   }"
  "GraphQL mutation to delete an issue relation.")

;;; High-level API Functions

(defun linear-api--make-vars (&rest kvs)
  "Build a JSON-serializable hash-table from key-value pairs KVS.
Keys should be strings.  Values equal to `linear-omit' are omitted.
Pass `:null' for an explicit JSON null, and `[]' for an empty JSON array."
  (let ((ht (make-hash-table :test #'equal)))
    (while kvs
      (let ((k (pop kvs))
            (v (pop kvs)))
        (unless (eq v 'linear-omit)
          (puthash k v ht))))
    ht))

(defun linear-api-fetch-bootstrap (callback &optional error-callback)
  "Fetch viewer, teams, and projects."
  (linear-api-request linear-api--query-bootstrap nil callback error-callback))

(defun linear-api-fetch-team-metadata (team-id callback &optional error-callback)
  "Fetch workflow states, labels, and members for TEAM-ID."
  (linear-api-request
   linear-api--query-team-metadata
   (linear-api--make-vars "teamId" team-id)
   (lambda (data)
     (funcall callback (alist-get 'team data)))
   error-callback))

(defun linear-api--fetch-paginated-issues (query container-key id-var-name id callback &optional error-callback)
  "Fetch all pages of issues using QUERY.
CONTAINER-KEY is `project' or `team'.  ID-VAR-NAME is the GraphQL variable
name string (\"projectId\" or \"teamId\").  CALLBACK receives the flat list
of issue alists."
  (let ((acc nil))
    (cl-labels
        ((fetch-page (cursor)
           (let ((vars (linear-api--make-vars
                        id-var-name id
                        "first" linear-api-page-size
                        "after" (if cursor cursor :null))))
             (linear-api-request
              query vars
              (lambda (data)
                (let* ((container (alist-get container-key data))
                       (issues-conn (alist-get 'issues container))
                       (nodes (alist-get 'nodes issues-conn))
                       (page-info (alist-get 'pageInfo issues-conn))
                       (has-next (alist-get 'hasNextPage page-info))
                       (end-cursor (alist-get 'endCursor page-info)))
                  (setq acc (nconc acc nodes))
                  (if (and has-next end-cursor)
                      (fetch-page end-cursor)
                    (funcall callback acc))))
              error-callback))))
      (fetch-page nil))))

(defun linear-api-fetch-project-issues (project-id callback &optional error-callback)
  "Fetch all issues belonging to PROJECT-ID."
  (linear-api--fetch-paginated-issues
   linear-api--query-project-issues 'project "projectId"
   project-id callback error-callback))

(defun linear-api-fetch-team-issues (team-id callback &optional error-callback)
  "Fetch all issues belonging to TEAM-ID."
  (linear-api--fetch-paginated-issues
   linear-api--query-team-issues 'team "teamId"
   team-id callback error-callback))

(defun linear-api-fetch-issue (id-or-identifier callback &optional error-callback)
  "Fetch full detail for issue ID-OR-IDENTIFIER."
  (linear-api-request
   linear-api--query-issue-detail
   (linear-api--make-vars "id" id-or-identifier)
   (lambda (data)
     (funcall callback (alist-get 'issue data)))
   error-callback))

(defun linear-api-create-issue (input callback &optional error-callback)
  "Create a Linear issue with INPUT hash-table."
  (linear-api-request
   linear-api--mutation-issue-create
   (linear-api--make-vars "input" input)
   (lambda (data)
     (let ((res (alist-get 'issueCreate data)))
       (if (alist-get 'success res)
           (funcall callback (alist-get 'issue res))
         (funcall (or error-callback #'message) "Issue creation failed"))))
   error-callback))

(defun linear-api-update-issue (issue-id input callback &optional error-callback)
  "Update ISSUE-ID with INPUT hash-table."
  (linear-api-request
   linear-api--mutation-issue-update
   (linear-api--make-vars "id" issue-id "input" input)
   (lambda (data)
     (let ((res (alist-get 'issueUpdate data)))
       (if (alist-get 'success res)
           (funcall callback (alist-get 'issue res))
         (funcall (or error-callback #'message) "Issue update failed"))))
   error-callback))

(defun linear-api-archive-issue (issue-id callback &optional error-callback)
  "Soft-delete (archive) ISSUE-ID."
  (linear-api-request
   linear-api--mutation-issue-archive
   (linear-api--make-vars "id" issue-id)
   (lambda (data)
     (if (alist-get 'success (alist-get 'issueArchive data))
         (funcall callback issue-id)
       (funcall (or error-callback #'message) "Archive failed")))
   error-callback))

(defun linear-api-unarchive-issue (issue-id callback &optional error-callback)
  "Restore archived ISSUE-ID."
  (linear-api-request
   linear-api--mutation-issue-unarchive
   (linear-api--make-vars "id" issue-id)
   (lambda (data)
     (if (alist-get 'success (alist-get 'issueUnarchive data))
         (funcall callback issue-id)
       (funcall (or error-callback #'message) "Unarchive failed")))
   error-callback))

(defun linear-api-delete-issue (issue-id callback &optional error-callback)
  "Permanently delete ISSUE-ID."
  (linear-api-request
   linear-api--mutation-issue-delete
   (linear-api--make-vars "id" issue-id)
   (lambda (data)
     (if (alist-get 'success (alist-get 'issueDelete data))
         (funcall callback issue-id)
       (funcall (or error-callback #'message) "Permanent delete failed")))
   error-callback))

(defun linear-api-create-comment (issue-id body callback &optional error-callback)
  "Create comment with BODY on ISSUE-ID."
  (linear-api-request
   linear-api--mutation-comment-create
   (linear-api--make-vars
    "input" (linear-api--make-vars "issueId" issue-id "body" body))
   (lambda (data)
     (let ((res (alist-get 'commentCreate data)))
       (if (alist-get 'success res)
           (funcall callback (alist-get 'comment res))
         (funcall (or error-callback #'message) "Comment creation failed"))))
   error-callback))

(defun linear-api-create-relation (issue-id related-issue-id type callback &optional error-callback)
  "Create relation of TYPE between ISSUE-ID and RELATED-ISSUE-ID.
TYPE is \"blocks\", \"duplicate\", or \"related\"."
  (linear-api-request
   linear-api--mutation-relation-create
   (linear-api--make-vars
    "input" (linear-api--make-vars
             "issueId" issue-id
             "relatedIssueId" related-issue-id
             "type" type))
   (lambda (data)
     (let ((res (alist-get 'issueRelationCreate data)))
       (if (alist-get 'success res)
           (funcall callback (alist-get 'issueRelation res))
         (funcall (or error-callback #'message) "Relation creation failed"))))
   error-callback))

(defun linear-api-delete-relation (relation-id callback &optional error-callback)
  "Delete issue relation RELATION-ID."
  (linear-api-request
   linear-api--mutation-relation-delete
   (linear-api--make-vars "id" relation-id)
   (lambda (data)
     (if (alist-get 'success (alist-get 'issueRelationDelete data))
         (funcall callback relation-id)
       (funcall (or error-callback #'message) "Relation deletion failed")))
   error-callback))

(provide 'linear-api)
;;; linear-api.el ends here
