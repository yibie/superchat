# Decision: List files for grep and find asynchronously

Status: implemented

## Problem

Profiling a `grep` and `find` run over a large non-project directory (`~` and
`~/Documents`) showed 78% of CPU time blocked on the Emacs main thread inside
`superchat-tools--files`: 51% in `file-relative-name`, 17% in
`directory-files-recursively`, and 7% in `file-symlink-p`.  Although `grep`
was already asynchronous, it collected its file list synchronously before
starting the `grep` process, and `find` was wholly synchronous.  The 10-second
deadline only stopped directory traversal, leaving the post-processing
`mapcar` and `sort` unbounded.

## Decision

- `superchat-tools--files` lists files asynchronously in a subprocess:
  `git ls-files -z --cached --others --exclude-standard` when `PATH` is in a
  Git project (respecting `.gitignore`), else `find` with `-name .git -prune`
  and `-print0` (also excluding directories and symlinks for `grep`).
- The process filter splits NUL-delimited paths incrementally, strips a
  leading `./`, and filters by the glob regexp without calling
  `file-relative-name`; `find` checks `file-directory-p` only on the returned
  `LIMIT` entries.
- `find` is defined `:async t`, and `grep` chains its file listing into
  `superchat-tools--grep` through one mutable stop handle so `superchat-cancel`
  stops either phase.

## Alternatives considered

- **Keep `directory-files-recursively` and optimize the Elisp loop.**
  Not taken: recursive directory traversal itself still blocks Emacs on large
  trees and cannot be interleaved with user input.

## Consequences

- Neither `find` nor `grep` blocks the Emacs main thread while scanning large
  directories, and both can be cancelled mid-scan.
- In a non-Git project directory (for example a bare `.project` without Git),
  listing falls back to `find` instead of `project-files`.
