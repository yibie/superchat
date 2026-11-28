# Decision: A check tagged fix goes to a model

Status: implemented

## Problem

A workflow's shell step that fails stops the workflow, whatever failed. A
check such as `make test` that exits 1 says the work is wrong, which a model
could put right; a command that is missing or runs out of time says the
workflow itself is broken, which only the person can. Both ended the same
way, so a workflow could not say "do this until the tests pass".

## Decision

A shell step tagged `fix` that exits 1 goes to a run before the workflow
fails: a run on the workflow's timeline with the step's `@MODEL` and a
prompt step's tools, given the step's code and the last
`superchat-tool-max-chars` of its output, and told to fix the work, not
the check. When that run ends `done`, the step runs again. After
`superchat-workflow-fixes` (a `defvar`, 3) such runs it fails as before.

- Only exit status 1 is fixed. Another status, a timeout or a signal fails
  the step at once: that is the check, or the machine, failing.
- `fix` on a step that is not shell is an error when the file is read.
- The fixing run counts as the step running: stopping the workflow cancels
  it, and a fixing run that does not end `done` fails the step.

## Alternatives considered

- Retries in the first workflow note were put off
  (`2026-11-25-a-workflow-is-an-org-file-a-person-writes.md`, "A DAG with
  `depends`, outputs and retries"). This is that retry, for one kind of
  step, and not a DAG.
- Every shell step that exits other than 0 goes to a model. Not taken: a
  plain `grep` or `test` exiting 1 is an answer, not broken work, and a
  workflow written before this rule would start asking a model.
- The exit-code contract of another Emacs agent workflow
  (smyrgeorge/doom's `agent-workflow`): 0 goes on, 1 goes to the agent, 3
  stops the run, and any other status or a timeout asks the person,
  because the script is broken. Taken in part: only 1 goes to a model.
  Status 3 and the others fail as any failed step does; a workflow has no
  way to ask the person between steps, and adding one is a larger rule.

## Consequences

- At level `auto` the fixing run can still change the check; the prompt
  only tells it not to. The person sees what it did on the timeline.
- Each fix is a run, with its rounds and its cost, on the same timeline:
  the next fix sees the earlier ones.
- The count restarts for each step.
- `superchat-workflow.el`'s cap rises from 360 to 420 for this rule and
  the next (`2026-11-28-a-workflow-goes-on-from-the-tape.md`), and the L4
  specification's ceiling from 1,350 to 1,500 words.
