# Decision: A workflow is an Org file a person writes

Status: implemented

## Problem

Superchat could chain work only in Elisp around `superchat-run`, or by
asking the model to follow a skill. A person who wants the same few steps
done again, in the same order, had no file to write them in and no command
to run them. An experiment on learning workflows from the Tape (three
Emacs tasks, `deepseek-flash`) found almost no step whose input came from
an earlier kept step, so a workflow is not learned: the person writes it.

## Decision

`superchat-workflow.el`, in L4, runs `workflows/NAME.org` under
`superchat-directory`, or any Org file given to
`superchat-workflow-run-file`. Each top-level heading is a step, run after
the one before on one new timeline; a heading tagged `skip` is left out.

- A heading may start with `@MODEL ` and then `#PATH `, as the lines of
  Superchat 1.x's `.workflow` files did.
- A step whose body has a source block is code: `emacs-lisp` or `elisp`
  is evaluated, `sh`, `bash` or `shell` runs asynchronously in the file's
  directory for at most `superchat-shell-seconds`. Any other step is a
  prompt, a `superchat-run`.
- `$input`, `$result`, `$stepN` and `$date` are filled in a prompt step's
  text. Code is never filled in: a Lisp step has `input`, `result`, `date`
  and `stepN` bound lexically, a shell step has them in its environment,
  so the code the person allowed is the code that runs, whatever a model
  answered or what input the model passed.
- The first failed step, or a run that does not end `done`, stops the
  workflow; its end is an `event` of type `workflow`, as are its start
  and each step's output
  (`2026-11-28-a-workflow-goes-on-from-the-tape.md`).
- Code runs with the person's rights in this Emacs, in no sandbox. A
  workflow with code asks once, before any step, through
  `superchat-permission-ask` with every code step shown, whatever the
  level, `auto` included. Unattended, it does not run.
- `superchat-workflow-stop` cancels a workflow; a step that signals as it
  starts (a missing `#PATH`) fails it; ON-DONE is called once.
- The tool `run_workflow`, class `exec`, lets the model run one by name,
  a listed name only, not a path, and stopping the call stops the
  workflow; its steps are not offered `run_workflow`;
  its description lists the workflows with their `#+description:`, so a
  request in plain words finds one.

## Alternatives considered

- Learning workflows from runs: an ordered-steps section written by
  `/learn` (`decisions/proposed/L5/2026-11-23-a-skill-says-the-order-of-its-steps.md`).
  The experiment found its trigger met in 0 of 9 runs, and a step that
  writes with `edit` is never seen by `/learn`. The person said learning it
  automatically is too much trouble and asked for an explicit command.
- A DAG with `depends`, outputs and retries, after dagu: put off. Linear
  steps with `$stepN` cover what the person asked for first.
- Steps as properties (`:TYPE:`, `:DEPENDS:`) in each heading: dropped
  for heading prefixes, which the person found simpler, as 1.x's were.
- One line per step, as 1.x's `.workflow`, with `!` for shell and `(` for
  Lisp: a step could not hold several lines, and a sentence opening with
  a parenthesis would read as Lisp. Source blocks are what an Org user
  writes anyway.
- Marking each heading `TODO`/`DONE` as it runs: it would rewrite the
  person's file; progress is on the Tape.
- Filling `$input` and the outputs into code as text, as 1.x did: what
  ran was not what the person was shown, and a model's answer or input
  could become Lisp or shell.
- Asking only by the permission level: code in a file is not a model's
  call the person watches, so it is always asked for.

## Consequences

- The product total rises to 7,300 lines, the module's cap is 360, and
  the L4 specification rises to 1,350 words; `AGENTS.md`, which now lets the 1.x workflow guide be read, to
  530 words.
- The `>>NAME` and `/workflow` commands, completion of names, and a
  heading's `/command` prefix are L5 and not built here.
- Code steps are not sandboxed: what the person allows runs as they do.
- `run_workflow` called from an unattended run refuses code, but its
  prompt steps run attended: the tool cannot tell that its caller is
  unattended. Its description lists every workflow in every request.
- Nothing requires the module yet; the tool exists in a chat only once L5,
  or the person, loads it.
- Prompt steps share their timeline, so a later step's model sees the
  earlier steps as conversation as well as through `$result`.
- After review: a stop, a quit in a step or in the question, and a
  failing append all end the workflow once, so nothing waits forever. A
  quit at the question is a refusal.
- A Lisp step's string is its output as it is; only other values are
  printed with `prin1`, so a later `$result` carries no quotes.
- A shell step's environment holds only the `stepN` its code names, so
  long earlier outputs do not overflow it.
- Only the first source block runs, and any source block makes a step
  code: an example in a prompt goes in `#+begin_example`.
- `run_workflow` runs in the calling timeline's scope, not that of the
  buffer current when the tool runs.
- A prompt step left `waiting` on a `later` answer fails the workflow,
  and its question stays on the timeline.
