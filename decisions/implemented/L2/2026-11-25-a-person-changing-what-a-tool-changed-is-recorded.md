# Decision: A person changing what a tool changed is recorded

Status: implemented

## Problem

A run can succeed and still be wrong: every call runs, nothing fails, and
the result is not what the person wanted. In the experiment on learning
skills from runs, the org task changed deadlines that were not overdue and
counted the days wrong, all through `eval_elisp` calls that succeeded. The
Tape had no sign of it, so neither `/learn` nor dreaming could learn from
it. What does show it is what the person does next: changing again, or
undoing, the text a run just changed. Superchat runs inside Emacs and can
see that; an agent outside the editor cannot.

## Decision

`superchat-tool-call` records the regions of live buffers that a tool's
function changes while it runs, not while the person is asked about the
call, through `after-change-functions`, for every
tool, so `eval_elisp` is covered as well as `edit` and `write`. For a day
after the `tool` entry, a command of the person's that changes one of those
regions appends, once per `tool` entry, a `rework` event whose `:refs` is
that entry, with the buffer, the file, the seconds since, and whether the
command was an undo. It records the fact, not the text the person wrote.

A change counts as the person's when `this-command` is set, no tool runs and
no revert is in progress; changes made between commands, by timers and
processes, are dropped at the next command. Typing just before or after the
region continues it and does not count. The event is appended after the
command, and an append that fails is shown in the echo area, so the
person's keystroke is never broken.

The code is part of `superchat-tools.el`, whose cap rises from 1000 to 1150
lines.

## Alternatives considered

- **A record per buffer, not per region.** The person keeps working in a
  file a run edited, so it would fire almost every time and say nothing.
- **Watching only `edit` and `write`.** The org case that started this wrote
  through `eval_elisp`, which would be missed.
- **Only a command by which the person says a run was wrong (`/wrong`).**
  Proposed in the same conversation; it relies on the person noticing and
  acting. The record makes the suspicion without them; such a command can
  still confirm it later.
- **Recording the text the person wrote.** Left out: the fact, the place and
  the time are what learning needs, and the text may be private.
- **A module of its own, `superchat-rework.el`.** The person decided that
  code under 500 lines does not get a new file.

## Consequences

- `rework` events are suspicions, not verdicts. The person may be going on
  with the work rather than correcting it, and a formatter run by the
  person's save counts as theirs.
- A change made by a timer while a command waits for input (inside the
  minibuffer, say) is taken for the person's.
- Only regions changed while a tool's function runs are watched; what an
  asynchronous tool changes later, through its process, is not.
- Nothing reads the events yet: `/learn` and dreaming are to use them in a
  later decision.
- A buffer that is read-only when the tool returns (an agenda, magit,
  a compilation log) is not watched: refreshing it erases what the tool
  put there, and that is not rework.
- Reverting is not the person's change, so discarding a tool's edit with
  `M-x revert-buffer`, `git restore` or a magit discard records nothing,
  though it is the plainest way to reject an edit. The rule keeps a revert
  that only reloads a file from counting.
- Only text in live buffers is watched: what `shell` changes on disk is
  not.
- Watches live in buffer-local variables and end with the buffer or Emacs,
  and with anything that kills local variables: a revert, or a change of
  major mode.
- A call that changes many separate places, a replacement across a large
  buffer say, leaves a pair of markers per place for a day, which slows
  every later change of that buffer a little. Adjacent changes are merged,
  but there is no limit.
