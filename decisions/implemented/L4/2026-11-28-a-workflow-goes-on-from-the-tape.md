# Decision: A workflow goes on from the Tape

Status: implemented

## Problem

A workflow that failed at step 4, or whose Emacs stopped while it ran, could
only be run again from step 1: its earlier runs were repeated, with their
time and cost. The Tape held the output of each code step, but not where
the workflow started, its input, or the output of a prompt step.

## Decision

A run with steps first appends an `event` `(:type "workflow" :file FILE
:input INPUT)`, and each step, prompt steps included, appends its output,
`(:type "workflow" :step N :output STRING)`. A file with no step is a
`user-error` before anything is appended, so an empty workflow leaves
nothing to resume.

`(superchat-workflow-resume TAPE &key unattended on-done)` goes on with the
workflow last started on TAPE. It reads the steps from the file as it is
now, takes the outputs on TAPE since the start as the first steps'
outputs, so `$result` and `$stepN` are as they were, and runs from the
step after them, on the same timeline and scope, ending as
`superchat-workflow-run` does. It asks about the code still to run, again,
as any run does; unattended, that code is refused.

It is a `user-error` when no workflow was started on TAPE or the last one
ended `done`, while the workflow or a run is going there, and while a
question waits there: a step whose run ended `waiting` left its question,
and `superchat-run` on that timeline would be an error.

## Alternatives considered

- Keep the file's text as it was on the start event and resume from that,
  as smyrgeorge/doom's `agent-workflow` keeps a copy of the workflow with
  each run. Not taken: a person usually resumes after a failure to run a
  step they have just corrected, which the copy would not see. The cost is
  that a file whose steps moved resumes by count, not by step.
- A state file and journal beside the Tape, as doom keeps (`state.json`,
  `journal.jsonl`). Not taken: the Tape already orders the events and
  survives Emacs.
- A command to choose a timeline and resume: left to L5, which already
  holds the workflow commands.

## Consequences

- A file that now has no more steps than the outputs on TAPE ends `done`
  with the last output.
- A step that was running when Emacs stopped runs again from its start. A
  prompt step that runs again sees on its timeline what the stopped run
  left there.
- Each prompt step's text is on the Tape twice: in its `assistant` entry
  and in its output event.
- The tool `run_workflow` cannot resume.
