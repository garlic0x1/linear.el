# linear.el

A Transient Emacs client for [Linear](https://linear.app), with zero required external Elisp dependencies (Emacs 29.1+).

> **Disclaimer:** This package was vibe-coded. Expect rough edges, but it works well enough for me.

## Installation

Requires Emacs 30+ (for built-in `use-package` `:vc`), `git`, and `curl`:

```elisp
(use-package linear
  :vc (:url "https://github.com/garlic0x1/linear.el"
       :rev :newest))
```

## Screenshots

### Issue List
![Issue List](screenshots/issue-list.png)

### Transient Menu
![Transient Menu](screenshots/transient-menu.png)

### Issue Detail
![Issue Detail](screenshots/issue-detail.png)

## Features

- **Collapsible Status-Grouped Issue List** — Browse issues grouped into collapsible sections by workflow status (`In Progress`, `Todo`, `Backlog`, `Done`, etc.).
- **Bulk Marking & Soft-Delete** — Mark multiple issues (including visual selections) for bulk edits, linking, sharing, or soft-deleting (archiving).
- **Magit-style Transient Menus** — Discoverable popups for creating, editing, filtering, sorting, linking, sharing, and authentication.
- **Share & Agent Context Export** — Copy issue URLs, Markdown links, identifiers, or full agent-ready Markdown context (metadata, relations, description, and comments).
- **Issue Linking & Relations** — Create and remove issue relations (`blocks`, `blocked by`, `relates to`, `duplicate`) and parent/sub-issue hierarchies.
- **Commit-buffer Prose Editing** — Write titles, Markdown descriptions, and comments in a dedicated edit buffer.
- **Single-Project Focus + Scope Switching** — Pin a project globally or per-repo via `.dir-locals.el`, and switch between Projects or Team scopes anytime.
- **OAuth 2.0 (PKCE) & Personal API Key Auth** — Zero-config OAuth login flow with automatic token refresh, or Personal API Key via `auth-source` / `LINEAR_API_KEY`.
- **Built-in Info Manual** — Full documentation integrated with Emacs Info.

## Setup

### 1. Authentication (OAuth 2.0 or Personal API Key)

**Option A — OAuth 2.0 login flow (`M-x linear-login`):**
1. Create an OAuth app at `https://linear.app/{{ USERNAME }}/settings/api/applications/new` (replacing `{{ USERNAME }}` with your Linear workspace slug) and set its **Callback URL** to `http://localhost` (matches `linear-oauth-redirect-uri`'s default; no local server is needed).
2. Run `M-x linear-login` (or `?` → `A` → `l`). It prompts for your Client ID, opens/copies the authorization link, and asks you to paste back either the full redirect URL (`http://localhost?code=...&state=...`) or just the `code` parameter.
3. It asks whether to save the token to `~/.authinfo` (set `linear-oauth-authinfo-file` to use another file, e.g. `~/.authinfo.gpg`). If you agree, it adds a `machine api.linear.app login oauth ...` entry that is kept up to date as the token auto-refreshes across restarts; otherwise the token lasts only for this Emacs session. Run `M-x linear-logout` to revoke the token and remove the entry.

**Option B — Personal API Key:**
Create a Personal API Key (**Linear Settings → Security & access → Personal API keys**) and configure via one of:

1. **`~/.authinfo.gpg`** (recommended):
   ```
   machine api.linear.app login apikey password lin_api_xxxxxxxxxxxxxxxx
   ```
2. **Environment variable**:
   ```bash
   export LINEAR_API_KEY="lin_api_xxxxxxxxxxxxxxxx"
   ```
3. **Elisp variable**:
   ```elisp
   (setq linear-api-key "lin_api_xxxxxxxxxxxxxxxx")
   ```

### 2. Emacs Configuration

```elisp
(use-package linear
  :load-path "~/git/linear.el"
  :commands (linear linear-set-project linear-dispatch linear-info)
  :custom
  (linear-default-project "My Project"))
```

Per-repository project scoping via `.dir-locals.el`:

```elisp
((nil . ((linear-default-project . "Linear Emacs Client"))))
```

Evil bindings activate automatically when `evil` is loaded (disable with `(setq linear-evil-enable nil)`).

## Keybindings

### Issue List (`linear-list-mode`)

| Key (Emacs) | Key (Evil Normal/Visual) | Action |
|---|---|---|
| `RET` | `RET` | Open issue detail (or toggle status header) |
| `TAB` / `S-TAB` | `TAB` / `za` / `zo` / `zc` / `zR` / `zM` | Fold / unfold status groups |
| `M-n` / `M-p` | `gj` / `gk` / `]]` / `[[` | Jump next / previous status group |
| `m` / `u` / `U` / `t` | `m` / `u` / `U` / `t` (Visual supported) | Mark / unmark / unmark all / toggle marks |
| `d` / `x` | `d` / `x` | Flag for soft-delete (archive) / execute |
| `c` | `c` | Create issue transient |
| `e` | `e` | Edit issue(s) transient (single or bulk) |
| `s` | `s` | Quick change state |
| `L` | `L` | Link / relate issues transient |
| `f` / `S` | `f` / `S` | Filter / sort transient |
| `P` | `P` | Switch project / team scope |
| `r` | `r` | Refresh from Linear (`C-u` refreshes metadata too) |
| `o` / `w` | `gx` / `Y` | Open in browser / Share menu (link or agent context) |
| `?` | `?` | Top-level `linear-dispatch` menu |

### Issue Detail (`linear-issue-mode`)

| Key (Emacs) | Key (Evil) | Action |
|---|---|---|
| `RET` | `RET` | Jump to linked issue / parent / sub-issue / URL |
| `^` | `C-o` / `^` | Back in issue history (or return to list) |
| `C` | `C` | Add comment |
| `u` | `u` | Unlink relation at point |
| `e` / `s` / `L` / `d` / `r` | `e` / `s` / `L` / `d` / `r` | Edit / state / link / archive / refresh |

### Edit Buffer (`linear-edit-mode`)

- `C-c C-c` or Evil `ZZ` — Submit
- `C-c C-k` or Evil `ZQ` — Cancel

## Running Tests

```bash
emacs -batch -L . -l ert -l test/linear-test.el -f ert-run-tests-batch-and-exit
```
