# L4 background: the work nobody watches

Part of the [specification](../SPEC.md). Modules: `superchat-inbox.el`,
`superchat-timer.el`, `superchat-workflow.el`. This layer is the personal agent at work while nobody
watches: it puts work in an inbox, starts runs for it, keeps timers and lets
a run tell the person something, and runs workflows. It uses L1, L2 and L3 through their public functions; L5 uses it.

## superchat-inbox.el

Work for a timeline that nobody is typing into goes through the inbox: it
waits while the timeline is busy and survives Emacs exiting.

- `(superchat-inbox-put TAPE TEXT &key source id unattended scope)` → the
  `inbox` entry it appends to TAPE, `:data` `(:source :id :unattended)`,
  and wakes the worker; nil, appending nothing, when an `inbox` entry with
  that SOURCE and ID is on the Tape. SCOPE is that of a new timeline, by
  default that of `default-directory`.
- An item is pending until a `user` entry of its timeline has its id in
  `:refs`. `(superchat-inbox-pending &optional TAPE)` → the pending items,
  oldest first, of TAPE or of every timeline.
- `(superchat-inbox-wake)`: the worker looks, from a timer of 0 seconds,
  once for any number of wakes. It is woken by a put, by the end of a run it
  started, and by the person or a package when Emacs starts. For each
  timeline with pending items, no run, no handoff and no question waiting,
  it starts one `superchat-run`: TEXT the items' texts, oldest first,
  joined by a blank line, each marked `[I/N] ` with its place when more
  than one came; REFS their ids; UNATTENDED when any item is,
  and then SYSTEM a few lines saying that nobody watches, that the person
  sees only what is sent and the questions, and to send only what they
  need to act on or asked for. A run of its that ends `waiting` is shown
  with `message`: `Superchat: TIMELINE waits for your answer: QUESTION`. A
  timeline whose run cannot start is shown with `message` and keeps its
  items; the others start.
- `superchat-inbox-pending` is in `superchat-agent-pending-functions`: a
  run at the round limit pauses while items wait for its timeline.
- A tool `send` (`text`), class `read`, appends an `event` of type `sent`
  with TEXT, shows its first line with `message`, and answers `Sent.`.
- `superchat-inbox-notify-functions` (a `defvar`, nil) are called with
  TAPE, TEXT and KIND: `sent` after `send`, `question` with that `message`
  of a waiting run. One that fails is shown; the others run.

## superchat-timer.el

Timers put work in the inbox (`superchat-inbox-put`); dreaming is one.

- A `timer` (`SPEC.md`) may still fire unless a `:cancel t` timer refs it,
  its `:until` has passed, or, a follow-up (`:at`), it fired.
  `(superchat-timer-list &optional TAPE)` → those, oldest first. A timer
  is due at the latest time, at or before now and, for a schedule, not
  before its own `:at`, that its `:at`, `:every` from `:from`, or local
  `:daily` names. A due timer puts `Your timer ID is due: TEXT`, unattended, as source
  `"timer"`, id `ID@SECONDS`: once per time, and once for all times missed
  while Emacs was closed.
- `(superchat-timer-start)`, an autoloaded command: put what is due and wake the worker
  now and every `superchat-timer-poll-seconds` (a `defvar`, 60).
  `(superchat-timer-cancel ID)` cancels.
- Deferred tools, class `write` (they make unwatched work): `follow_up` (`in` ≥ 60
  seconds, `text`), not to split work; `schedule` (`every` ≥ 60 or `daily`
  `"HH:MM"`, `text`), first due one period after it is set, with `:until`
  `superchat-timer-days` (a `defvar`, 7) days later. Both refuse when the
  timeline has `superchat-timer-max` (a `defvar`, 8) timers that may still
  fire. Class `read`: `cancel_timer` (`id`). Dreaming has no `:until`.
- `(superchat-timer-dream SCOPE &optional OFF)` turns dreaming on for
  SCOPE and returns its timer: a `daily` `"03:00"` timer on a new timeline
  of SCOPE, data `:dream t`, whose text asks to review the notes, replace
  or retire with `note` (`replaces`, `retire`) those that repeat, are wrong,
  or are out of date, and to delete and send nothing; one per scope, known
  by `:dream`, never by its text.
  With OFF it cancels that timer. When it puts its item, each function of
  `superchat-timer-dream-functions` (a `defvar`) is called with SCOPE; a
  text one returns is sent from its timeline, and one that fails is shown.
- `(superchat-inbox-sent TAPE TEXT)` appends the `sent` event of TEXT to
  TAPE and notifies, as `send` does.

## superchat-workflow.el

A workflow is an Org file of steps run one after another; a person writes
it, nothing learns it.

- A workflow NAME is the file `NAME.org` under `workflows/` in
  `superchat-directory`. `(superchat-workflow-list)` → `(:name :description
  :file)` for each, by name; DESCRIPTION is its `#+description:` line.
- `(superchat-workflow-steps FILE)` → its steps, in order: one per top-level
  heading, its subheadings part of its body, one tagged `skip` left out.
  A heading may start with `@MODEL ` (the model of that step) and then
  `#PATH ` (a file whose text is put after the step's text). A step whose
  body has a source block is code, its first block: `emacs-lisp` or `elisp` is Lisp, `sh`,
  `bash` or `shell` a shell command, another language an error. Any other
  step is a prompt: the heading, then the body without its property drawer;
  an example in it goes in `#+begin_example`. A file with no step is a
  `user-error`.
- In a prompt step's text, `$input` is the input, `$result` the output of
  the step before, `$stepN` that of step N from 1 (skipped steps not counted),
  `$date` today's `YYYY-MM-DD`; any other `$` text stays. Code is never
  filled in, so what was asked about is what runs: a Lisp step has `input`,
  `result`, `date` and `stepN` bound lexically, a shell step has `input`,
  `result`, `date` and the `stepN` its code names in its environment.
- `(superchat-workflow-run WORKFLOW INPUT &key scope unattended on-done)`
  → the timeline it runs on, a new one of SCOPE, else of the scope of
  `default-directory`.
  WORKFLOW is a NAME or a file. A prompt step is a `superchat-run`
  on that timeline with its model and tools `(except "run_workflow")`, and
  its output is the run's `:text`; a run paused at its round limit fails. A
  Lisp step is read and evaluated with lexical binding, its output a string
  value as it is, another printed with `prin1`, C-g interrupting it; a shell step runs, asynchronously, with
  `shell-file-name` in the file's directory for at most
  `superchat-shell-seconds`, its output what it printed, failing when it
  exits other than 0 or runs out of time. A shell step tagged `fix` (on
  another step an error) that exits 1 goes first to a run as a prompt
  step's, with its code and the last `superchat-tool-max-chars` of its
  output, told to fix the work, not the check; that run done, the step
  runs again, at most `superchat-workflow-fixes` (a `defvar`, 3) times. Lisp and `#PATH` see the file's directory as
  `default-directory`; a step that signals as it starts fails. A run with
  steps first appends an `event` `(:type "workflow" :file FILE :input
  INPUT)`, and each step its output, `(:type "workflow" :step N :output
  STRING)`.
- Code runs with the person's rights in this Emacs, in no sandbox. Before
  any step, a workflow with code asks once, through
  `superchat-permission-ask` with tool name `workflow` and its code steps
  verbatim, whatever the level, on every run; only `allow` or `always` runs it, and
  a quit is a refusal. Unattended,
  it does not ask and does not run.
- The first step that fails or quits, or a run that does not end `done`, stops the
  workflow; ON-DONE gets, once, `(:status done :output LAST)`, `(:status
  failed :step N :error TEXT)`, `(:status refused)` when it was not
  allowed to run, or `(:status cancelled)` after `(superchat-workflow-stop
  TAPE)`, which stops the step running; the end is also appended as an `event` `(:type
  "workflow" :status STATUS)`, and ON-DONE is called even when that fails.
- `(superchat-workflow-resume TAPE &key unattended on-done)` → TAPE: the
  workflow last started on TAPE, read from its file as it is now, goes on
  after the steps with an output there, those outputs its `$stepN`, as a
  run does, asking only about the code still to run. When it ended `done`
  or never started, the timeline is busy or a question waits, a
  `user-error`.
- `(superchat-workflow-run-file FILE INPUT)`, an autoloaded command: runs any Org file
  as a workflow and shows its end with `message`.
- Tool `run_workflow` (`name`, `input`), class `exec`, asynchronous: runs
  NAME, a listed name only, in the scope of the calling timeline, and answers with its output or its failure;
  stopping the call stops the workflow. Called from an unattended run,
  code is refused, but its prompt steps run attended. Its description lists
  each workflow with its description.
