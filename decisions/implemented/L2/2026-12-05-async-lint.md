# Decision: Run lint commands asynchronously after edit and write

Status: implemented

## Problem

`superchat-lint-command` waited synchronously on its subprocess with
`accept-process-output` for up to `superchat-lint-seconds` (20 seconds).  Any
project using `superchat-lint-project-command` or `superchat-lint-functions`
with a shell linter froze the Emacs main thread on every `edit` or `write`
call and could not be cancelled through `superchat-cancel`.

## Decision

- `(superchat-lint-check FILE &optional ON-DONE)` and functions returned by
  `superchat-lint-command` accept an optional `ON-DONE` callback.  Without
  `ON-DONE` they behave synchronously as before; with `ON-DONE`, command
  checks run asynchronously with a process sentinel and timer, returning a
  stop function (or `nil` when every check finished synchronously).
- `edit` and `write` in `superchat-tools.el` are defined `:async t`.  The
  buffer edit and `save-buffer` still run synchronously (preserving undo and
  rework change tracking), then `superchat-lint-check` runs with `ON-DONE`.

## Alternatives considered

- **Keep `superchat-lint-check` synchronous until a user hits it.**
  Not taken: `superchat-lint-command` was the last remaining synchronous
  subprocess wait in L2 tools; adding an optional `ON-DONE` keeps full
  compatibility with existing callers while eliminating the freeze.

## Consequences

- External linters configured via `superchat-lint-project-command` or
  `superchat-lint-command` no longer block Emacs and can be stopped by
  `superchat-cancel` (the file edit itself is already saved).
- When no external lint command runs, `edit` and `write` deliver their result
  immediately with no extra event-loop turn.
