# Notes

One line each: what seems missing or wrong in SPEC.md, and why. Nothing is built from this file.
- L5: text sent while a run the inbox or a timer started goes is queued, not steered: that run's ON-DONE (the worker's) does not give back :steers, so it would be lost. Steering into it needs the worker to hand :steers back, e.g. as new inbox items.
- L5: `superchat-workflow-resume` (L4) has no command, so a person cannot pick the timeline of a workflow that failed or whose Emacs stopped and go on with it; a `/workflow` command or a key where timelines are listed would call it with that timeline.
- L3: a skill tool evaluates its CODE in the running Emacs with no time limit, as `eval_elisp` did before `superchat-eval-seconds` (decisions/implemented/L2/2026-12-13-eval-elisp-stopped-by-a-watchdog.md): a skill whose code never ends holds Emacs until a person presses `C-g`. The same watchdog around its evaluation would settle it.
