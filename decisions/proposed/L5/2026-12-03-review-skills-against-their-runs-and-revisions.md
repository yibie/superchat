# Decision: Review skills against their runs and revisions

Status: proposed

## Problem

`/learn` (`superchat-learn.el`) turns cited `eval_elisp` code from past runs
into two artifacts beside a skill: guidance in `SKILL.md` and callable
deferred tools in `interface.eld`. Once saved, neither artifact is checked
against how later runs actually perform with it:

- `/skills review` checks only mechanical duplicates in `interface.eld`,
  package version drift, and overlapping recipes by reading `SKILL.md` text
  alone. It never inspects `interface.eld` together with Tape runs that
  loaded or called the skill.
- `rework` events (`decisions/implemented/L2/2026-11-25-a-person-changing-what-a-tool-changed-is-recorded.md`)
  are already recorded when the person edits or undoes what a tool changed,
  alongside `:error`, `redirect`, and `paused` events, but nothing reads
  them yet.
- `SKILL.md` and `interface.eld` are overwritten in place. When a guidance
  edit or newly learned section hurts later runs, there is no prior snapshot
  to compare against or revert to, and no way to undo a bad instruction in
  `SKILL.md` while keeping a working helper in `interface.eld`.

Meta^n (University of Minnesota & Seoul National University,
https://github.com/minnesotanlp/meta-n) studies this problem directly. A
single fixed meta-prompt reads execution traces and, from the third layer
onward, the source code written by earlier layers, producing separated
pre-task guidance and callable helper functions. Three empirical findings
matter for Superchat:

1. **Guidance and helpers must be managed and reverted separately.** On
   LawBench, a fourth layer reverted an over-prescriptive guidance rule from
   layer three while keeping its label-processing helper, raising the score
   from 0.773 to 0.833. In the Gemma ablation on CO-Bench, removing guidance
   dropped the score from 0.845 to 0.751, whereas removing the tool library
   dropped it to 0.825: guidance has the larger effect, and also the higher
   risk of over-steering.
2. **Iterations regress often, so shallower versions must be kept.** Adding
   a third layer lowered scores on roughly 40% of per-task comparisons;
   keeping shallower candidates in an archive lets a task fall back instead
   of losing prior gains.
3. **Weak traces improve when paired with stronger traces.** Passing the
   best-performing trace for a task alongside weak traces and prior code
   gives the fixed review prompt concrete contrast. In Superchat's own
   replay (`decisions/proposed/L4/2026-11-19-facts-of-the-project-learned-in-dreaming.md`),
   showing a model only failing runs caused it to invent false project facts
   repeatedly (`scripts/check.sh` exiting 0, 7 times; `save_buffer`, 8
   times).

## Proposal

L5 only (`superchat-learn.el` and `spec/L5-interface.md`), using existing L1
Tape queries, L3 `superchat-run`, and L4 `superchat-timer-dream-functions`.
No change to L0–L4, no new Tape entry kind, and no change to the L3 agent
loop.

- **Revision log beside each skill (`history.eld`).** Whenever `/learn` or
  `/skills review` saves `SKILL.md` or `interface.eld`, or when `/skills
  review` sees a file whose contents differ from the latest saved entry
  (from manual edits), append a revision record `(:at TIME :skill STRING
  :interface LIST)` to `history.eld` beside the skill. TIME is the save time
  (or the newer file's mtime for manual edits). Nothing is overwritten
  without a prior copy.
- **Skill run attribution from Tape proxy signals (code, no model).** A run
  (entries from a `user` entry to the next) touches skill NAME when it
  contains a `load` event naming a `NAME__*` tool, a `tool` entry for a
  `NAME__*` tool, or a `read` call whose path is that skill's `SKILL.md`.
  Because interactive Emacs work has no benchmark grader, code scores each
  touching run from signals already on the Tape:
  - negative: `NAME__*` `tool` entries with `:error t`, `rework` events
    citing any tool call of that run, `redirect` or `paused` events, and
    round count;
  - positive: ending `done` with none of those negative signals, low round
    count, and `NAME__*` tool results cited in the final `assistant`
    entry's `:refs`.
  Each run is bucketed against the latest `history.eld` entry with `:at` at
  or before the run's `user` entry `:at`, enabling before-vs-after
  comparison on the latest revision.
- **Mechanical findings and independent revert in `/skills review` and
  dreaming.** Extend `superchat-learn--findings` with two code-only checks:
  - an interface entry `NAME__TOOL` with failing calls or `rework` events
    since the latest revision (showing counts);
  - a skill whose runs after the latest revision show a higher rate of
    errors, `rework`, or `redirect` than runs before it.
  In `*superchat: skills review*`, keep the rule that nothing changes
  without a key: alongside `d` (drop interface entry) and `RET` (open
  `SKILL.md`), add keys to revert `SKILL.md` alone (`R`) or `interface.eld`
  alone (`I`) to the previous entry in `history.eld`, asking confirmation,
  so guidance and tools can always be rolled back independently.
  `superchat-learn-dream` continues to send at most one daily notice when
  code finds anything.
- **One fixed, contrast-driven review prompt.** Replace the overlap-only
  model pass in `/skills review` with one fixed ephemeral, tool-free prompt
  per skill that has touching runs (the prompt itself is never edited by the
  model). Its input holds four bounded parts:
  1. current `SKILL.md` and `interface.eld`;
  2. what changed since the previous revision in `history.eld`, if any;
  3. up to 3 worst runs touching the skill (compact summary: user request,
     tool calls, error lines, `rework`/`redirect`/`paused` events);
  4. up to 3 cleanest runs touching the same skill, as positive contrast.
  The prompt asks for separated, evidence-cited suggestions only (the model
  writes no file):
  - **Guidance to revert or tighten** in `SKILL.md` (naming the section and
    which trace shows it caused churn or rework);
  - **Guidance to add** in `SKILL.md` (grounded in the contrast between a
    weak run and a clean run);
  - **Interface tool to keep, fix, or drop** in `interface.eld` (citing the
    failing or reworked calls).
  When no skill has touching runs yet, fall back to the existing overlap
  check.
- **Before any code: offline replay on the person's Tape.** Run a read-only
  script over the person's Tape to count runs touching learned skills, how
  many carry `:error`, `rework`, `redirect`, or `paused`, and run the fixed
  review prompt offline on those pairs. Build only if the proxy signals
  separate genuinely bad runs from clean ones and the separated guidance vs.
  tool suggestions are accurate enough to act on.
- **Caps.** `superchat-learn.el` is at 860 of 880 lines, total product code
  is at 7274 of 7300 lines, and `spec/L5-interface.md` is at 5119 of 5120
  words. Building this requires raising those caps (or moving skill review
  into its own L5 module if the person prefers); exact numbers are set when
  accepted.

## Alternatives considered

- **Online evolutionary search over candidate skill stacks (Meta^n's
  `EvolutionaryOrchestrator`, best-of-N per task).** Discussed in this
  conversation and not taken: daily Emacs tasks have no automated per-task
  grader, and running multiple candidate stacks per user request is
  prohibitive in latency and tokens.
- **Automatic silent injection or application of `pre_process` guidance and
  tool edits during dreaming.** Discussed in this conversation and rejected
  by the existing rule (`decisions/implemented/L5/2026-11-21-dreaming-finds-what-a-skill-needs-and-the-person-acts.md`):
  an unattended run must not change the person's tools or instructions
  without approval.
- **Nested runtime meta-layers inside L3 (`superchat-agent.el`).** Discussed
  in this conversation and not taken: wrapping the live agent loop adds
  complexity to L3 and pushes against the 7300-line cap. Keeping iteration
  offline on Tape traces and `skills/` achieves depth across revisions
  without complicating runtime execution.
- **Learning prose project facts from failing runs alone in dreaming
  (`decisions/proposed/L4/2026-11-19-facts-of-the-project-learned-in-dreaming.md`).**
  Previously proposed and paused after replay showed the model repeating
  false conclusions when shown only failing runs with no positive contrast
  and no execution-backed artifact. Pairing weak and clean runs around an
  existing skill's guidance and callable tools directly addresses that
  failure mode.
- **Keep `/skills review` limited to duplicate entries, version drift, and
  prose overlap.** Always open if the offline Tape replay shows too few
  skill-touching runs or noisy proxy signals to justify raising the caps.

## Replay

On 2026-12-03, a read-only replay ran over the person's Tape
(`~/.config/nova-emacs/superchat-next/tape.sqlite`: 2026-11-14 to 2026-12-03,
7202 entries, 47 timelines, 236 non-ephemeral runs):

- Only 2 skills exist (`calendar` from `/learn` with 2 interface entries;
  `disk-raccoon` installed manually with 0).
- `SKILL__TOOL` calls on the whole Tape: 0. `load` events: 1 (`describe`).
  `SKILL.md` reads: 2 (`calendar` once, `disk-raccoon` once).
- `rework` events on the whole Tape: 1 (`#6692`, editing `diary.org` 56,885 s
  later — normal next-day continuation, not a correction).
- After `Sources:` began (`#4390`), 83 successful `eval_elisp` calls produced
  only 19 cited recipes (`22.9%`, across 8 of 22 runs), while 71 `eval_elisp`
  errors formed 66 same-run error-to-recovery pairs that `/learn` ignores.

There is not enough skill traffic on the Tape to justify raising the caps for
this proposal yet; it stays `proposed`. The same replay exposed sharper
bottlenecks in L1–L3 memory and retrieval (`notes` prompt overflow, multi-word
search failures, BM25 clipping loss, and `54.5%` accidental note deletions),
captured in four separate L1–L3 proposals of the same date.

## Acceptance criteria

- Before any code: offline replay over the person's Tape reports the number
  of skill-touching runs, their negative/positive signal breakdown, and
  sample review outputs on paired runs for the person to judge.
- Saving a skill with `/learn` or modifying it through `/skills review`
  records the previous `SKILL.md` and `interface.eld` in `history.eld`;
  reverting `SKILL.md` with `R` restores the prior guidance while leaving
  `interface.eld` untouched, and reverting `interface.eld` with `I`
  restores the prior tools while leaving `SKILL.md` untouched.
- A scripted Tape with a `NAME__TOOL` call that fails or has a `rework`
  event causes `/skills review` (and `superchat-learn-dream`) to report a
  mechanical finding naming that tool and its count.
- A scripted Tape with runs before and after a `history.eld` revision where
  post-revision runs carry `redirect` or `rework` events reports a
  regression finding for that skill.
- When `/skills review` invokes the model on a skill with both a failing or
  reworked run and a clean run, the single ephemeral tool-free request
  includes the skill's `SKILL.md`, its `interface.eld`, the prior revision
  diff when present, and both the weak and clean traces, and modifies no
  files.

## Risks

- **Proxy signals are noisy.** `rework` events are suspicions, not verdicts
  (the person may continue editing rather than undo a mistake), and a long
  hard task legitimately takes more rounds than a trivial one. Grouping by
  skill mitigates this only partly; human review before acting remains
  essential.
- **Small sample size per revision.** A personal Emacs user may invoke a
  given skill only a handful of times per month, so before-vs-after rates
  can swing on one or two runs; findings must show raw counts (`2/3 runs`),
  not just percentages.
- **Manual edits between reviews.** If the person edits `SKILL.md` twice
  outside `/learn` before running `/skills review`, `history.eld` captures
  the state at review time (with file mtime), not the intermediate edit.
- **Context budget for the review prompt.** Large `SKILL.md` files plus
  six traces can bloat a review request; each trace must be clipped to
  calls, error lines, and events rather than full tool outputs.
- **Cap pressure.** `superchat-learn.el`, total lines, and
  `spec/L5-interface.md` are all within 26 lines or 1 word of their current
  limits, so implementing this requires explicit cap increases or a module
  split.
