# Decision: A process outside Emacs stops `eval_elisp` after its seconds

Status: implemented

## Problem

`eval_elisp` evaluates the model's code on Emacs's main thread with no time
limit.  On 2026-12-13 a model (deepseek-flash) sent a loop meant to read a
file form by form:

    (condition-case e
        (while t (push (list (line-number-at-pos (point))
                             (ignore-errors (car (read (current-buffer)))))
                       res))
      (error ...))

`ignore-errors` swallowed the end of file that was meant to end `while t`.
The loop ran until Emacs was killed: 100% CPU, 38–52 GB resident, the
server not answering.  Only `C-g` could stop it, and only a person watching
could press it.

A timer cannot stop it: no timer runs while Lisp runs.  `with-timeout` is a
timer.  The round limit of L3 counts model responses, and the call never
returned to give one.

## Decision

- `superchat-eval-seconds` (a `defvar`, 30).  Before the forms run,
  `eval_elisp` starts `sh -c "sleep N; while kill -s USR1 <emacs-pid>; do
  sleep 1; done"`.  When the forms end, by value, error or quit, the process
  is deleted.  It sends the signal again each second in case one is lost, or
  is taken by a nested `eval_elisp` that a sentinel ran while the code
  waited.
- While the forms run, `debug-on-event` is bound to `sigusr1`.  Emacs turns
  that signal into a quit that `inhibit-quit` cannot hold back, sets
  `debug-on-quit` and asks for the debugger at the next call.
- `signal-hook-function` and `debugger` are bound to one function that throws
  out of the evaluation when `debug-on-quit` is set.  The signal hook sees the
  quit before any handler in the model's code, so code that catches the quit
  (`(condition-case nil ... (t nil))`) is stopped too.  `debug-on-quit` and
  `debug-on-next-call` are bound to nil, so nothing is left asking for the
  debugger afterwards.
- The result is the error `Stopped after N seconds: Emacs waits while the code
  runs`.  The person's `C-g` does not set `debug-on-quit`, so it still reaches
  `superchat-tool-call` and gives `Interrupted by the user.`
- The tool's description tells the model that Emacs waits while the code runs
  and that every loop must end.

## Alternatives considered

- **Run `eval_elisp` in an `emacs --batch` child.**  A child can be killed
  on a timer like `shell`, but it sees none of the running Emacs: no buffers,
  windows, loaded packages or variables.  `eval_elisp` is the tool that acts
  on the running Emacs (SPEC.md), so this would take away what it is for.
- **Catch the quit with `debugger` alone, without `signal-hook-function`.**
  Tried first.  Under ERT, which wraps each test in `handler-bind`, about
  three signals in five were lost when the code caught the quit: the loop
  went on until a second signal came.  With `signal-hook-function` every
  signal stopped it at once.
- **Static checks (lint) on the code.**  Whether code ends cannot be decided
  in general, and this loop has balanced parentheses and nothing odd.

## Consequences

- A loop the model writes wrongly holds Emacs for at most
  `superchat-eval-seconds`, not for good.
- Work the code did before it was stopped (a changed buffer, a set variable)
  stays, as with `C-g`.
- A single long call into C that does not check for quitting (one regexp
  search over a huge buffer) is not stopped, as with `C-g`.
- Anything that waits for the person inside the code (a minibuffer
  question, a TRAMP password) or rightly runs long (`package-install`, tests
  run in this Emacs) is cut off after 30 seconds, part done.
- While the code runs, `kill -USR2` no longer brings up the debugger:
  `debug-on-event` is `sigusr1` then.  `C-g` or `kill -USR1` stops it.
- A signal that lands after the code ended is harmless: `special-event-map`
  binds `sigusr1` to `ignore`.
- Code that rightly runs longer than 30 seconds needs a larger
  `superchat-eval-seconds`, set before the call (the watchdog has already
  started when the code runs), or goes through `shell`.
- Tested in batch Emacs (`test/test-tools.el`,
  `superchat-tools-eval-elisp-stopped-after-its-seconds`): the loop above,
  code that catches the quit, code with `inhibit-quit` t, byte-compiled code,
  each stopped in about 0.1 s with the limit at 0.1.  Also in a daemon
  Emacs (`emacs -Q --bg-daemon`), the call made from a process sentinel as a
  model's reply makes it: each stopped at 1.01 s with the limit at 1, no
  `*Backtrace*`, no watchdog left running.  Not yet in the GUI (NS) Emacs.
