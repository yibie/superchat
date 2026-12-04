# Decision: Recall forwards view filters and reads past timelines and windows

Status: implemented

## Problem

On 2026-12-03, an audit of all 70 `recall` and 22 `tape_query` calls on the
person's Tape found two sources of friction in L2 retrieval:

1. `superchat-recall--view` forwarded only `(:query :name :id :limit)` and
   silently ignored `:around` and `:kinds` that the model passed in real runs.
2. `superchat-recall--view` hardcoded `:tape superchat-tool-tape` and had no
   window view around an entry id, forcing 6 of 22 `tape_query` SQL calls plus
   an extra `load_tools` hop just to read an id range or another timeline.

## Decision

Across L1 (`spec/L1-memory.md`, `superchat-view.el`) and L2
(`spec/L2-capabilities.md`, `superchat-recall.el`):

- **L1 `window` view and single-entry rendering.** Built-in view `window`
  takes `:id` and optional `:around` (default 3) and returns entry `:id` with
  up to `AROUND` neighbours on each side in its timeline. When
  `superchat-view-render` receives a single entry (such as `window` with
  `:around 0`), it skips the 400-character `tool` cut and bounds it only by
  `MAX-CHARS`.
- **L2 `recall` forwarding and rank preservation.** `recall` accepts optional
  `around` (number), `kinds` (comma-separated validated kind names), and
  `tape` (overriding `superchat-tool-tape` when given), and passes
  `KEEP-ORDER` non-nil to `superchat-view-render` for `search`.
- **`tape_query` stays deferred.** Its description now lists `timer` and
  `inbox` alongside the other entry kinds.

## Alternatives considered

- **Make `tape_query` always offered instead of improving `recall`.**
  Not taken: `recall` is already offered on every turn and simpler for fast
  models (`deepseek-flash` ran 99.6% of runs on the Tape).
- **Add four separate session tools (`sessions_list`, `sessions_search`,
  `sessions_read`, `sessions_query`).** Rejected per `SPEC.md` rule 10:
  `recall` already dispatches across views through one tool.

## Consequences

- Models can filter `search` by `kinds` and `around`, jump into any past
  timeline with `conversation` + `tape`, and inspect exact entries or
  neighbourhoods with `window` in one hop without loading `tape_query`.
- `recall(view="search")` now preserves the highest-ranked BM25 hits when
  output reaches the 6000-character budget.
- Invalid `kinds` signal an error instead of being silently ignored.
