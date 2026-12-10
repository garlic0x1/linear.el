;;; linear-oauth.el --- OAuth 2.0 + PKCE login flow for linear.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: linear.el contributors
;; Keywords: tools, comm

;;; Commentary:

;; Implements Linear's OAuth 2.0 authorization code flow with PKCE (S256),
;; token persistence, automatic refresh with refresh-token rotation, and
;; token revocation:
;; https://linear.app/developers/oauth-2-0-authentication
;;
;; Interactive entry points:
;; - `linear-oauth-login' (aliased as `linear-login')
;; - `linear-oauth-logout' (aliased as `linear-logout')
;; - `linear-oauth-status'

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'transient)
(require 'url-parse)
(require 'url-util)
(require 'linear-api)
(require 'linear-cache)

(defcustom linear-oauth-client-id nil
  "Linear OAuth application Client ID.
When nil, `linear-oauth-login' prompts interactively."
  :type '(choice (const :tag "Prompt during login" nil)
                 (string :tag "Client ID"))
  :group 'linear)

(defcustom linear-oauth-client-secret nil
  "Optional Linear OAuth application Client Secret (string or 0-arg function).
Leave nil when using a public OAuth client with PKCE."
  :type '(choice (const :tag "None (PKCE public client)" nil)
                 (string :tag "Client Secret")
                 (function :tag "Function returning secret"))
  :group 'linear)

(defcustom linear-oauth-redirect-uri "http://localhost"
  "Redirect URI configured in your Linear OAuth application.
Set the exact same URL (e.g. \"http://localhost\") in your Linear OAuth app's
Callback URLs.  You do not need a running local server: after Linear redirects
your browser, copy the full redirect URL (or just the `code' query parameter)
and paste it back into Emacs."
  :type 'string
  :group 'linear)

(defcustom linear-oauth-scopes "read,write"
  "Comma-separated Linear OAuth scopes requested during login."
  :type 'string
  :group 'linear)

(defcustom linear-oauth-use-pkce t
  "When non-nil, use PKCE (S256) in the OAuth authorization flow."
  :type 'boolean
  :group 'linear)

(defcustom linear-oauth-browse-url 'ask
  "Whether `linear-oauth-login' opens the authorization link in a browser.
`t' opens automatically, `ask' prompts first, `nil' only displays and copies
the link."
  :type '(choice (const :tag "Ask before opening" ask)
                 (const :tag "Always open in browser" t)
                 (const :tag "Only display and copy link" nil))
  :group 'linear)

(defcustom linear-oauth-token-file
  (expand-file-name "linear-oauth-token.json" user-emacs-directory)
  "File where Linear OAuth tokens are stored (with 0600 permissions).
Supports `.gpg' extensions transparently via Emacs EPA if desired."
  :type 'file
  :group 'linear)

(defcustom linear-oauth-authorize-url "https://linear.app/oauth/authorize"
  "Linear OAuth 2.0 authorization endpoint."
  :type 'string
  :group 'linear)

(defcustom linear-oauth-token-url "https://api.linear.app/oauth/token"
  "Linear OAuth 2.0 token exchange and refresh endpoint."
  :type 'string
  :group 'linear)

(defcustom linear-oauth-revoke-url "https://api.linear.app/oauth/revoke"
  "Linear OAuth 2.0 token revocation endpoint."
  :type 'string
  :group 'linear)

(defvar linear-oauth--token nil
  "In-memory cached OAuth token alist.")

(defvar linear-oauth--token-loaded nil
  "Non-nil once `linear-oauth-token-file' has been checked.")

(defvar linear-oauth--refresh-waiters nil
  "List of (CALLBACK . ERROR-CALLBACK) waiting on an in-flight token refresh.")

;;; PKCE & Random Helpers

(defun linear-oauth--random-bytes (n)
  "Return a unibyte string of N random bytes."
  (let ((bytes
         (when (and (file-readable-p "/dev/urandom")
                    (executable-find "dd"))
           (with-temp-buffer
             (set-buffer-multibyte nil)
             (let ((coding-system-for-read 'binary))
               (when (zerop (call-process "dd" nil (list t nil) nil
                                          "if=/dev/urandom"
                                          (format "bs=%d" n)
                                          "count=1"))
                 (buffer-string)))))))
    (if (and (stringp bytes) (= (length bytes) n))
        bytes
      (let ((s (make-string n 0)))
        (dotimes (i n)
          (aset s i (random 256)))
        s))))

(defun linear-oauth-generate-verifier ()
  "Generate a URL-safe random PKCE code verifier (43 chars)."
  (base64url-encode-string (linear-oauth--random-bytes 32) t))

(defun linear-oauth-generate-state ()
  "Generate a URL-safe random CSRF state token."
  (base64url-encode-string (linear-oauth--random-bytes 24) t))

(defun linear-oauth-pkce-challenge (verifier)
  "Compute RFC 7636 S256 PKCE code_challenge for VERIFIER."
  (base64url-encode-string (secure-hash 'sha256 verifier nil nil t) t))

(defun linear-oauth--resolve-client-secret ()
  "Return resolved client secret string, or nil."
  (let ((sec (if (functionp linear-oauth-client-secret)
                 (funcall linear-oauth-client-secret)
               linear-oauth-client-secret)))
    (when (and (stringp sec) (not (string-empty-p (string-trim sec))))
      (string-trim sec))))

;;; URL & Form Encoding / Parsing

(defun linear-oauth--encode-form (params)
  "Encode PARAMS alist of (KEY . VALUE) as application/x-www-form-urlencoded.
Pairs with nil values are omitted."
  (mapconcat
   (lambda (pair)
     (format "%s=%s"
             (url-hexify-string (car pair))
             (url-hexify-string (cdr pair))))
   (seq-filter (lambda (p) (and (cdr p) (not (string-empty-p (cdr p))))) params)
   "&"))

(defun linear-oauth-build-authorize-url (client-id redirect-uri scopes state &optional code-challenge)
  "Build the Linear OAuth authorization URL with query parameters."
  (let ((params `(("client_id" . ,client-id)
                  ("redirect_uri" . ,redirect-uri)
                  ("response_type" . "code")
                  ("scope" . ,scopes)
                  ("state" . ,state)
                  ,@(when code-challenge
                      `(("code_challenge" . ,code-challenge)
                        ("code_challenge_method" . "S256"))))))
    (concat linear-oauth-authorize-url "?" (linear-oauth--encode-form params))))

(defun linear-oauth-parse-callback-input (input &optional expected-state)
  "Extract the OAuth authorization code from INPUT.
INPUT may be a full redirect URL (\"http://localhost?code=...\"),
a query string (\"code=...&state=...\"), or a bare authorization code.
When INPUT contains a `state' parameter and EXPECTED-STATE is non-nil,
verifies that they match."
  (let* ((trimmed (string-trim (or input "")))
         (cleaned (replace-regexp-in-string "\\`[\"'<]+\\|[\"'<>]+\\'" "" trimmed)))
    (when (string-empty-p cleaned)
      (user-error "Authorization code or redirect URL cannot be empty"))
    (if (or (string-match-p "\\`https?://" cleaned)
            (string-search "?" cleaned)
            (string-match-p "\\`\\(code\\|error\\|state\\)=" cleaned))
        (let* ((query-str
                (cond
                 ((string-match-p "\\`https?://" cleaned)
                  (let* ((parsed (url-generic-parse-url cleaned))
                         (path-and-query (url-filename parsed)))
                    (if (and path-and-query (string-search "?" path-and-query))
                        (substring path-and-query (1+ (string-search "?" path-and-query)))
                      "")))
                 ((string-search "?" cleaned)
                  (let ((after (substring cleaned (1+ (string-search "?" cleaned)))))
                    (if-let* ((hash (string-search "#" after)))
                        (substring after 0 hash)
                      after)))
                 (t cleaned)))
               (params (url-parse-query-string query-str))
               (err (cadr (assoc "error" params)))
               (err-desc (cadr (assoc "error_description" params)))
               (code (cadr (assoc "code" params)))
               (state (cadr (assoc "state" params))))
          (when err
            (user-error "Linear OAuth error: %s%s"
                        err
                        (if err-desc (format " (%s)" err-desc) "")))
          (when (and expected-state state (not (equal state expected-state)))
            (user-error "OAuth state mismatch (possible CSRF or stale redirect URL)"))
          (unless (and code (not (string-empty-p code)))
            (user-error "No `code' parameter found in redirect URL"))
          code)
      cleaned)))

;;; Token Persistence

(defun linear-oauth--load-token ()
  "Load OAuth token alist from `linear-oauth-token-file' into memory."
  (setq linear-oauth--token-loaded t)
  (when (and linear-oauth-token-file (file-readable-p linear-oauth-token-file))
    (condition-case err
        (with-temp-buffer
          (insert-file-contents linear-oauth-token-file)
          (let ((parsed (json-parse-string (buffer-string)
                                           :object-type 'alist
                                           :array-type 'list
                                           :null-object nil
                                           :false-object nil)))
            (setq linear-oauth--token parsed)))
      (error
       (message "Warning: could not read %s: %s"
                linear-oauth-token-file (error-message-string err))
       (setq linear-oauth--token nil))))
  linear-oauth--token)

(defun linear-oauth--save-token (token-alist)
  "Persist TOKEN-ALIST to memory and `linear-oauth-token-file' with 0600 mode."
  (setq linear-oauth--token token-alist
        linear-oauth--token-loaded t)
  (when linear-oauth-token-file
    (let* ((dir (file-name-directory linear-oauth-token-file))
           (ht (make-hash-table :test #'equal)))
      (when (and dir (not (file-directory-p dir)))
        (make-directory dir t))
      (dolist (pair token-alist)
        (when (cdr pair)
          (puthash (symbol-name (car pair))
                   (if (and (eq (car pair) 'scope) (listp (cdr pair)))
                       (vconcat (cdr pair))
                     (cdr pair))
                   ht)))
      (let ((coding-system-for-write 'utf-8))
        (with-temp-file linear-oauth-token-file
          (insert (json-serialize ht) "\n"))
        (ignore-errors
          (set-file-modes linear-oauth-token-file #o600))))))

(defun linear-oauth-clear-token ()
  "Clear in-memory OAuth token and delete `linear-oauth-token-file'."
  (setq linear-oauth--token nil
        linear-oauth--token-loaded t)
  (when (and linear-oauth-token-file (file-exists-p linear-oauth-token-file))
    (delete-file linear-oauth-token-file)))

(defun linear-oauth-token ()
  "Return the current OAuth token alist, loading from disk if needed."
  (unless linear-oauth--token-loaded
    (linear-oauth--load-token))
  linear-oauth--token)

(defun linear-oauth-access-token ()
  "Return the stored OAuth access token string, or nil."
  (alist-get 'access_token (linear-oauth-token)))

(defun linear-oauth-token-expired-p (&optional token skew-seconds)
  "Return non-nil if TOKEN is expired or within SKEW-SECONDS of expiry.
SKEW-SECONDS defaults to 60."
  (when-let* ((tok (or token (linear-oauth-token)))
              (expires-at (alist-get 'expires_at tok)))
    (>= (float-time) (- expires-at (or skew-seconds 60)))))

(defun linear-oauth--parse-token-response (raw-body &optional fallback-client-id)
  "Parse OAuth token endpoint JSON RAW-BODY into a normalized token alist."
  (let* ((decoded (if (multibyte-string-p raw-body)
                      raw-body
                    (decode-coding-string raw-body 'utf-8)))
         (parsed (json-parse-string decoded
                                    :object-type 'alist
                                    :array-type 'list
                                    :null-object nil
                                    :false-object nil))
         (err (alist-get 'error parsed))
         (err-desc (alist-get 'error_description parsed))
         (access (alist-get 'access_token parsed)))
    (when err
      (error "OAuth token error: %s%s"
             err (if err-desc (format " (%s)" err-desc) "")))
    (unless (and (stringp access) (not (string-empty-p access)))
      (error "OAuth response missing access_token"))
    (let* ((now (floor (float-time)))
           (expires-in (alist-get 'expires_in parsed))
           (expires-at (when (numberp expires-in) (+ now expires-in)))
           (cid (or fallback-client-id
                    linear-oauth-client-id
                    (alist-get 'client_id (linear-oauth-token)))))
      `((access_token  . ,access)
        (token_type    . ,(or (alist-get 'token_type parsed) "Bearer"))
        (refresh_token . ,(alist-get 'refresh_token parsed))
        (scope         . ,(alist-get 'scope parsed))
        (expires_in    . ,expires-in)
        (expires_at    . ,expires-at)
        (obtained_at   . ,now)
        (client_id     . ,cid)))))

;;; Token Exchange, Refresh & Revoke

(defun linear-oauth-exchange-code (code client-id redirect-uri &optional verifier callback error-callback)
  "Exchange authorization CODE for OAuth tokens at `linear-oauth-token-url'."
  (let* ((secret (linear-oauth--resolve-client-secret))
         (body (linear-oauth--encode-form
                `(("grant_type"    . "authorization_code")
                  ("code"          . ,code)
                  ("redirect_uri"  . ,redirect-uri)
                  ("client_id"     . ,client-id)
                  ("client_secret" . ,secret)
                  ("code_verifier" . ,verifier))))
         (headers '(("Content-Type" . "application/x-www-form-urlencoded")))
         (on-err (or error-callback
                     (lambda (msg) (message "Linear OAuth error: %s" msg)))))
    (linear-api-http-post
     linear-oauth-token-url
     body
     headers
     (lambda (raw)
       (condition-case err
           (let ((tok (linear-oauth--parse-token-response raw client-id)))
             (linear-oauth--save-token tok)
             (linear-cache-clear)
             (when callback (funcall callback tok)))
         (error (funcall on-err (error-message-string err)))))
     on-err)))

(defun linear-oauth-refresh-token (callback &optional error-callback)
  "Refresh the stored OAuth access token using the stored refresh token.
Immediately persists the rotated refresh token returned by Linear.
Coalesces concurrent refresh calls so the refresh token is not double-spent."
  (let* ((tok (linear-oauth-token))
         (refresh (alist-get 'refresh_token tok))
         (client-id (or (alist-get 'client_id tok) linear-oauth-client-id))
         (secret (linear-oauth--resolve-client-secret))
         (on-err (or error-callback
                     (lambda (msg) (message "Linear OAuth refresh error: %s" msg)))))
    (cond
     ((not (and refresh (not (string-empty-p refresh))))
      (funcall on-err "No OAuth refresh token available; run M-x linear-login"))
     ((not (and client-id (not (string-empty-p client-id))))
      (funcall on-err "Missing OAuth client_id for refresh; set `linear-oauth-client-id' or run M-x linear-login"))
     (linear-oauth--refresh-waiters
      ;; Already refreshing — queue waiter to avoid invalidating rotated token
      (push (cons callback on-err) linear-oauth--refresh-waiters))
     (t
      (setq linear-oauth--refresh-waiters (list (cons callback on-err)))
      (let ((body (linear-oauth--encode-form
                   `(("grant_type"    . "refresh_token")
                     ("refresh_token" . ,refresh)
                     ("client_id"     . ,client-id)
                     ("client_secret" . ,secret))))
            (headers '(("Content-Type" . "application/x-www-form-urlencoded")))
            (finish (lambda (ok val)
                      (let ((waiters (nreverse linear-oauth--refresh-waiters)))
                        (setq linear-oauth--refresh-waiters nil)
                        (dolist (w waiters)
                          (if ok
                              (when (car w) (funcall (car w) val))
                            (when (cdr w) (funcall (cdr w) val))))))))
        (linear-api-http-post
         linear-oauth-token-url
         body
         headers
         (lambda (raw)
           (condition-case err
               (let ((new-tok (linear-oauth--parse-token-response raw client-id)))
                 ;; Preserve previous refresh_token only if server omitted one
                 (unless (alist-get 'refresh_token new-tok)
                   (setf (alist-get 'refresh_token new-tok) refresh))
                 (linear-oauth--save-token new-tok)
                 (funcall finish t new-tok))
             (error (funcall finish nil (error-message-string err)))))
         (lambda (err)
           (funcall finish nil err))))))))

;;; Interactive Commands

(defun linear-oauth--show-link-buffer (url)
  "Display authorization URL in a readable `*linear-oauth*' buffer."
  (let ((buf (get-buffer-create "*linear-oauth*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Linear OAuth 2.0 Login\n" 'face 'bold)
                (make-string 50 ?─) "\n\n"
                "1. Open this authorization link in your browser:\n\n"
                "   " (propertize url 'face 'link) "\n\n"
                "   (The link has also been copied to your clipboard.)\n\n"
                "2. Authorize access in Linear.\n"
                "3. Copy either the full redirect URL from your browser's\n"
                "   address bar OR just the `code' query parameter, and\n"
                "   paste it into the minibuffer prompt below.\n")
        (goto-char (point-min)))
      (special-mode))
    (display-buffer buf)
    buf))

;;;###autoload
(defun linear-oauth-login (&optional prompt-client-id)
  "Log in to Linear via OAuth 2.0 (with PKCE).
Generates an authorization URL, displays and copies it (and optionally
opens it in your browser), then prompts for the redirect URL or
authorization code returned by Linear.

With prefix argument PROMPT-CLIENT-ID, always prompt for the Client ID."
  (interactive "P")
  (let* ((client-id (or (and (not prompt-client-id)
                             (stringp linear-oauth-client-id)
                             (not (string-empty-p linear-oauth-client-id))
                             linear-oauth-client-id)
                        (let ((cid (string-trim
                                    (read-string "Linear OAuth Client ID: "
                                                 (and (stringp linear-oauth-client-id)
                                                      linear-oauth-client-id)))))
                          (when (string-empty-p cid)
                            (user-error "Linear OAuth Client ID is required"))
                          (setq linear-oauth-client-id cid))))
         (redirect-uri (or (and (stringp linear-oauth-redirect-uri)
                                (not (string-empty-p linear-oauth-redirect-uri))
                                linear-oauth-redirect-uri)
                           (let ((uri (string-trim
                                       (read-string "Redirect URI: "
                                                    "http://localhost"))))
                             (when (string-empty-p uri)
                               (user-error "Redirect URI is required"))
                             (setq linear-oauth-redirect-uri uri))))
         (state (linear-oauth-generate-state))
         (verifier (when linear-oauth-use-pkce (linear-oauth-generate-verifier)))
         (challenge (when verifier (linear-oauth-pkce-challenge verifier)))
         (auth-url (linear-oauth-build-authorize-url
                    client-id redirect-uri linear-oauth-scopes state challenge))
         (link-buf (linear-oauth--show-link-buffer auth-url)))
    (kill-new auth-url)
    (unwind-protect
        (progn
          (when (or (eq linear-oauth-browse-url t)
                    (and (eq linear-oauth-browse-url 'ask)
                         (y-or-n-p "Authorization link copied.  Open in browser? ")))
            (browse-url auth-url))
          (let* ((response (read-string "Paste Linear redirect URL or authorization code: "))
                 (code (linear-oauth-parse-callback-input response state)))
            (message "Exchanging authorization code with Linear...")
            (linear-oauth-exchange-code
             code client-id redirect-uri verifier
             (lambda (tok)
               (let ((exp (alist-get 'expires_in tok))
                     (has-ref (alist-get 'refresh_token tok)))
                 (message "Linear OAuth login succeeded!%s%s  Run M-x linear to start."
                          (if exp (format " (expires in %dh)" (/ exp 3600)) "")
                          (if has-ref " [auto-refresh enabled]" ""))))
             (lambda (err)
               (message "Linear OAuth login failed: %s" err)))))
      (when (buffer-live-p link-buf)
        (kill-buffer link-buf)))))

;;;###autoload
(defalias 'linear-login #'linear-oauth-login)

;;;###autoload
(defun linear-oauth-logout ()
  "Revoke the stored Linear OAuth token and delete local credentials."
  (interactive)
  (let* ((tok (linear-oauth-token))
         (refresh (alist-get 'refresh_token tok))
         (access (alist-get 'access_token tok))
         (revoke-tok (or refresh access))
         (hint (if refresh "refresh_token" "access_token")))
    (if (not revoke-tok)
        (progn
          (linear-oauth-clear-token)
          (linear-cache-clear)
          (message "No Linear OAuth token stored (local cache cleared)"))
      (when (y-or-n-p "Revoke Linear OAuth token and log out? ")
        (let ((body (linear-oauth--encode-form
                     `(("token" . ,revoke-tok)
                       ("token_type_hint" . ,hint))))
              (headers '(("Content-Type" . "application/x-www-form-urlencoded"))))
          (linear-oauth-clear-token)
          (linear-cache-clear)
          (linear-api-http-post
           linear-oauth-revoke-url
           body
           headers
           (lambda (_raw)
             (message "Logged out and revoked Linear OAuth token"))
           (lambda (err)
             (message "Cleared local OAuth token (remote revoke returned: %s)" err))))))))

;;;###autoload
(defalias 'linear-logout #'linear-oauth-logout)

;;;###autoload
(defun linear-oauth-status ()
  "Display the current Linear authentication status in the echo area."
  (interactive)
  (let ((tok (linear-oauth-token)))
    (cond
     ((and (stringp linear-api-key) (not (string-empty-p linear-api-key)))
      (message "Linear auth: explicit `linear-api-key'"))
     ((alist-get 'access_token tok)
      (let* ((exp (alist-get 'expires_at tok))
             (left (and exp (- exp (floor (float-time)))))
             (status (cond
                      ((null left) "no expiry recorded")
                      ((<= left 0) "expired (will auto-refresh)")
                      (t (format "valid for %dm" (max 1 (/ left 60))))))
             (ref (if (alist-get 'refresh_token tok) "refresh token present" "no refresh token")))
        (message "Linear auth: OAuth 2.0 (%s, %s)" status ref)))
     (t
      (message "Linear auth: no OAuth token stored (using auth-source / LINEAR_API_KEY, or run M-x linear-login)")))))

;;;###autoload
(defun linear-oauth-refresh ()
  "Interactively refresh the stored Linear OAuth access token."
  (interactive)
  (linear-oauth-refresh-token
   (lambda (tok)
     (let ((exp (alist-get 'expires_in tok)))
       (message "Linear OAuth token refreshed%s"
                (if exp (format " (expires in %dh)" (/ exp 3600)) ""))))
   (lambda (err)
     (message "Linear OAuth refresh failed: %s" err))))

;;;###autoload
(transient-define-prefix linear-auth-transient ()
  "Manage Linear OAuth 2.0 authentication."
  ["Linear Authentication"
   ("l" "Login via OAuth 2.0 (browser link -> code/URL)" linear-login)
   ("s" "Show auth status" linear-oauth-status)
   ("r" "Refresh OAuth token" linear-oauth-refresh)
   ("x" "Logout & revoke token" linear-logout)])

(provide 'linear-oauth)
;;; linear-oauth.el ends here
