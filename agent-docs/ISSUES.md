# Known Issues (Bugs)

Review date: 2026-12-09. Scope: all `*.el` files at commit `08ba801`.
The test suite passes (18/18), so none of these are covered by tests.

Security findings are in [SECURITY.md](SECURITY.md). Prioritized work is in
[TODO.md](TODO.md).

---

## Data loss / destructive

### I1. Edit text is lost when a submit fails
**Where:** `linear-edit.el:65-73` (`linear-edit-commit`)

`on-commit` sends an async request, and the buffer is killed straight away.
If the create, update, or comment call fails (network error, validation error,
bad state ID), the user's title, description, or comment is gone.

**Fix:** Keep the buffer, perhaps buried or hidden, until the success callback
runs. On failure, show the buffer again with the error message.

### I2. Opening an edit buffer silently wipes an in-progress draft
**Where:** `linear-edit.el:95-115` (`linear-edit-open`)

Buffer names are fixed (`*linear-new-issue*`, `*linear-desc: ENG-1*`,
`*linear-comment: ENG-1*`), and `erase-buffer` runs with no check for unsaved
changes. Starting a second "new issue" while drafting one deletes the first.

**Fix:** If the buffer exists, is modified, and is in `linear-edit-mode`, either
switch to it or ask before erasing. Another option is
`generate-new-buffer-name`.

### I3. Setting labels can clear every label on all targets without asking
**Where:** `linear-transient.el:171-178`, `:294-307`

- `completing-read-multiple` accepts an empty input, and the result is
  `labelIds: []` on every marked issue.
- If team metadata did not load, or `team-id` is nil, there are no choices, so
  an empty input is the only thing the user can enter.
- For bulk edits, labels come from the first target's team and are applied to
  issues from other teams.

**Fix:** Confirm before clearing. Refuse when no labels are loaded. Check that
all targets are in the same team, or resolve labels per team.

### I4. Bulk "set state" applies one team's state ID to every team
**Where:** `linear-transient.el:239-251` (`linear-set-state`)

Workflow state IDs belong to one team. The state is chosen from the first
target's team and sent for every target. In a project with several teams, issues
from the other teams fail.

**Fix:** Group targets by team. Either prompt once per team, or match the chosen
state by name or type to each team's equivalent state.

### I5. Archive and hard delete in the transient have no error callback
**Where:** `linear-transient.el:353-399`

`linear-edit-archive-targets` and `linear-edit-hard-delete-targets` pass no
error callback. When an operation fails, `remaining` is never decremented, the
list is never refreshed, and the summary message never appears. If some
operations succeed and others fail, the UI stays stale.

**Fix:** Add an error callback that decrements `remaining` and reports the
failure, as `linear-list-execute-flagged` does.

---

## Correctness

### I6. An empty answer in a picker sends `{}` to the API
**Where:** `linear-transient--pick-*`, `linear-edit-set-priority`,
`-set-assignee`, `-set-project`, `linear-link--create-relation`,
`linear-link-set-parent`

`completing-read` with require-match returns `""` on an empty RET, so the
picker returns nil. `json-serialize` turns nil into `{}`. This was checked:
the result is `{"priority":{}}`. The server rejects it with a confusing error.

**Fix:** In each picker, `user-error` when the answer is nil.

### I7. Create options are silently dropped or come from the wrong team
**Where:** `linear-transient.el:423-582`

- A state, assignee, label, or parent that does not match is ignored with no
  warning.
- The state, assignee, and label readers use the default team, not the team
  chosen with `--team`.
- The project defaults to the current scope even when `--team` names a team
  outside that project.
- `--parent` resolves only through the cache (`linear-cache-get-issue`).

**Fix:** Readers should use the `--team` value when it is set. Report any option
that cannot be resolved instead of dropping it.

### I8. Interactive prompts and window changes run inside process callbacks
**Where:** `linear.el:129-174`; `linear-transient.el:323-345`

On a cold cache, `linear` and `linear-set-project` call `completing-read` and
`pop-to-buffer-same-window` from inside the curl sentinel callback. The prompt
appears after an unpredictable delay, and the buffer opens in whatever window is
selected at that moment. Errors show up as "error in process sentinel".
`linear-edit-open-description` and `linear-edit-open-title-and-description`
open buffers the same way after a fetch, and they do not handle a nil `full`
issue.

**Fix:** Record the original window and buffer and restore them before showing
anything. Consider bootstrapping synchronously, with a timeout, before
prompting.

### I9. Old identifiers stay in the issue cache
**Where:** `linear-cache.el:244-277`

Issues are stored under both the UUID and the identifier. When an issue moves
team, its identifier changes (`ENG-12` becomes `OPS-3`), but the old identifier
key still points to stale data. `linear-cache-remove-issue` removes only the
current identifier.

### I10. A summary refresh overwrites the detailed `parent` field
**Where:** `linear-cache.el:253`

The summary `parent` has no `state`, and `parent` is not in the list of
preserved keys. Each list refresh therefore drops the parent's state from the
issue detail view until the issue is fetched again.

### I11. Missing or inaccessible scopes look like empty scopes
**Where:** `linear-api.el:563-589` (`linear-api--fetch-paginated-issues`)

When the project or team is null, the callback receives `nil`, and the list
shows "No issues in this scope" instead of an error.

### I12. Lists are silently cut off
**Where:** `linear-api.el` queries

`teams(first: 50)`, `projects(first: 100)`, `comments(first: 50)`,
`children(first: 30)`, `relations(first: 30)`, and `labels(first: 10)` on list
items are never paginated. The detail view and agent-context export can be
incomplete with no sign of it.

### I13. Refresh responses can arrive out of order
**Where:** `linear-list.el:821-857`

There is no request token. If two refreshes for the same scope overlap, the one
that finishes last wins, even if it is older. After a scope switch, the "Loaded N
issues for X" message can name the old scope.

**Fix:** Keep a buffer-local generation counter. Ignore responses whose
generation does not match.

### I14. Switching scope can create duplicate list buffers
**Where:** `linear.el:145`

`rename-buffer ... t` can produce `*linear: Foo*<2>`. Later,
`linear-list-open-scope` calls `get-buffer-create` on the plain name and gets a
different buffer for the same scope.

### I15. Hidden marks reappear later
**Where:** `linear-list.el:507-530`

Marks or delete flags on issues hidden by a filter are not acted on, but they
stay in `linear-list--marks`. They reappear, still flagged, once the filter is
cleared. Marked issues in collapsed sections are acted on, although the
confirmation prompt does list them.

### I16. Edits have no conflict check
**Where:** `linear-edit.el:150-195`

Title and description updates overwrite the server copy, with no `updatedAt`
check against changes made elsewhere since the buffer opened.
