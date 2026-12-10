# Security Review

Review date: 2026-12-09. Scope: all `*.el` files at commit `08ba801`.

Findings are ordered by severity.

## S1. API key exposed in the process list (Medium)

**Where:** `linear-api.el:253-313` (`linear-api--curl-request`)

The `Authorization: <key>` header is passed to curl as a command-line `-H`
argument. While a request is running, any local user can read the key with
`ps aux`, and Emacs shows it in `M-x list-processes`.

**Fix:** Do not put the key in argv. Options:
- Write the header to a temporary file that only the user can read (mode 0600)
  and pass `-H @/path/to/file`. Delete the file in the sentinel.
- Or send a curl config on stdin (`--config -`) that holds both the header and
  the body. Stdin currently carries the body (`--data-binary @-`), so the body
  must move into the config block or a temporary file.

## S3. Mode-line `%` codes from untrusted issue text (Low, display only)

**Where:**
- `linear-issue.el:195-198`: `header-line-format` is built with `format` from
  the issue title.
- `linear-list.el:369-376, 389`: the `(:eval ...)` header inserts the scope
  name and filter query.

The header line treats `%` as a mode-line code, so a title such as
`"Ship 100% done"` displays wrong. These codes cannot run code, but
issue titles come from anyone in the workspace.

**Fix:** Escape untrusted text with `(string-replace "%" "%%" s)` before putting
it in the header line.

## S4. Agent-context export carries untrusted content (Informational)

**Where:** `linear-share.el` (`linear-share-copy-agent-context`)

Descriptions and comments written by anyone in the workspace are copied
verbatim into text meant for an AI agent. This is a prompt-injection route.

**Fix:** Mention this in the docs. You could also wrap the user-written sections
in clear delimiters, for example a fenced "untrusted content" block.

## Confirmed OK

- GraphQL values are sent as JSON-encoded `variables`, never inserted into the
  query string, so there is no query injection.
- curl verifies TLS by default and does not follow redirects (no `-L`).
- `linear-default-project` is limited by `:safe #'stringp` and only selects a
  project.
- `linear-api-endpoint` and `linear-api-key` are not marked safe as local
  variables, so `.dir-locals.el` cannot silently send traffic and the key
  to another host.
- API keys are not included in error messages: curl stderr and HTTP bodies hold
  no request headers.
