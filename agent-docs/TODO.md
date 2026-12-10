# TODO

Prioritized from [SECURITY.md](SECURITY.md) (S*) and [ISSUES.md](ISSUES.md) (I*).

## P0: Fix first

- [ ] **S1** Move the API key out of curl argv: use a 0600 header file or `--config -`.
- [ ] **I1** Keep edit buffers open until the submit succeeds, and show them again on error.
- [ ] **I2** Do not erase a modified edit buffer. Reuse it or ask first.
- [ ] **I3** Confirm before clearing labels. Refuse when no labels are loaded. Handle targets from more than one team.
- [ ] **I4** Map the chosen state to each target's team for bulk "set state".

## P1: Correctness

- [ ] **I5** Add error callbacks to archive and hard delete in `linear-transient.el`.
- [ ] **I6** Make every picker `user-error` on an empty or nil answer.
- [ ] **I7** Create options: use the `--team` value in readers, and report options that do not resolve.
- [ ] **I8** Do not prompt or change windows from process callbacks without restoring context. Handle a nil `full` issue.
- [ ] **I13** Add a generation token to `linear-list-refresh` and drop stale responses.
- [ ] **I11** Show an error when a project or team returns null.
- [ ] **S3** Escape `%` in header-line strings built from issue or scope text.

## P2: Robustness / polish

- [ ] **I9** Remove stale identifier keys when an issue's identifier changes.
- [ ] **I10** Add `parent` to the detail keys kept by `linear-cache-put-issue`.
- [ ] **I12** Paginate teams, projects, comments, children, and relations, or show when results are cut off.
- [ ] **I14** Avoid duplicate `*linear: X*<2>` buffers when switching scope.
- [ ] **I15** Clear or show marks on issues hidden by a filter.
- [ ] **I16** Check `updatedAt` for conflicts before overwriting the title or description.
- [ ] **S4** Document the prompt-injection risk of agent-context export. Consider marking untrusted content.

## Tests to add

- [ ] A failed submit keeps the edit buffer and its contents (I1).
- [ ] Reopening a modified edit buffer keeps the draft (I2).
- [ ] Bulk state and label updates across two teams (I3, I4).
- [ ] Archive or delete with one failure still refreshes and reports (I5).
- [ ] Empty picker input signals `user-error` and sends no request (I6).
- [ ] An out-of-order refresh response is ignored (I13).
- [ ] curl argv does not contain the API key (S1). Stub `make-process` and inspect `:command`.
