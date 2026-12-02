# Decision: eval_elisp prints shared and cyclic values with print-circle

Status: implemented

## Problem

A call of `eval_elisp` returned a mounted ETAF application, a `cl-defstruct`
record whose nodes point to their parents, their children and their owner.
Printing it with `prin1-to-string` expanded every shared part once for each
way to reach it: Emacs sat at 100% CPU and grew to several gigabytes inside
the C printer, so `superchat-tools--cut` never ran and the person could not
leave but by `C-g`, three times in a row. `superchat-tool-plain`, which
copies lists and vectors to drop text properties, had the same blow-up on
any value that shares a part with itself, and lost the shared identity that
printing with `print-circle` needs.

## Decision

- `eval_elisp` prints each value with `print-circle` non-nil, and so does
  the value of a skill's interface tool.
- `superchat-tool-plain` keeps what is shared and what is cyclic: a pair or
  vector met a second time is the copy already made, so the copy has the
  shape of the value and is made in time proportional to its size.

## Alternatives considered

- Bind `print-length` and `print-level`. Not taken, for the reason of
  [Text a request cannot carry](2026-11-20-text-a-request-cannot-carry.md):
  it would cut the values the model asked for, and it does not stop the
  blow-up of a wide shared structure.
- Bind `print-circle` and leave `superchat-tool-plain` as it was. Not taken:
  the copy itself takes exponential time on a value that shares a part with
  itself, before anything is printed.
- Skip records in the copy and print them as they are. Not taken: that is
  how records already pass `superchat-tool-plain`, and printing one without
  `print-circle` is the case that froze Emacs.

## Consequences

- A value with shared or cyclic parts prints with `#1=` and `#1#` labels,
  readable by the model, in time proportional to its size.
- A string that appears twice is still printed twice, without properties.
- `superchat-tools.el` grows by about ten lines; its cap is 1020.
