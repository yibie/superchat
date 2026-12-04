# Decision: Search matches words and keeps the best hits

Status: implemented

## Problem

On 2026-12-03, an offline replay of the person's Tape (7202 entries, 47
timelines, 70 `recall` calls, 22 `tape_query` calls) found three defects in
L1 search and rendering that hurt closed-loop retrieval over the event log:

1. **Multi-word queries failed as a single literal phrase.**
   `superchat-tape-search` wrapped the entire query in one double-quoted FTS5
   string (`"diary journal 日记"`), requiring an exact contiguous substring.
   Of 38 real `recall(view="search")` calls, 13 returned empty (`34.2%`); 12
   of those 13 were space-separated multi-word queries, and SQLite's `trigram`
   tokenizer cannot match terms shorter than 3 characters (common in Chinese).
2. **Clipping dropped the highest-ranked FTS5 hits.**
   `superchat-view--search` re-sorted hits into ascending `:id` order before
   `superchat-view-render` clipped to 6000 characters by dropping smallest
   `:id` first. Across 14 clipped real searches, 8 (`57.1%`) dropped the #1
   BM25 hit and 10 (`71.4%`) dropped at least one top-3 hit because the
   relevant entry was older.
3. **Rendered headers omitted high-scent pointers.**
   `superchat-view-render` formatted every header as `#ID KIND YYYY-MM-DD HH:MM`,
   omitting `note` `:title` and omitting `:tape` even when entries spanned
   multiple timelines.

## Decision

In L1 (`superchat-tape.el`, `superchat-view.el`, `spec/L1-memory.md`):

- **Tokenised `superchat-tape-search`.** Whitespace splits QUERY into
  plain-text terms. When every term has at least three characters, each term
  is quoted for FTS and joined with `OR`, ordered by FTS `rank` (entries
  matching more terms rank higher). When any term is shorter than three
  characters, each term matches with `text LIKE ? ESCAPE '\'` joined with
  `OR`, ordered by matched-term count descending, then `id DESC`.
- **Rank-preserving `search` and `superchat-view-render`.**
  `superchat-view--search` returns each hit with its `:around` neighbours
  best hit first (deduplicated, neighbours in id order).
  `superchat-view-render` takes an optional third argument `KEEP-ORDER`: when
  non-nil, entries over `MAX-CHARS` are dropped from the tail instead of
  smallest `:id` first, ending with `[N lower-ranked entries left out]`.
- **High-scent headers in `superchat-view-render`.** A block header appends
  `  TAPE` whenever `ENTRIES` span more than one timeline, and `  TITLE` on a
  `note` entry that has `:title`. Single-timeline headers stay concise.

## Alternatives considered

- **Join multi-word terms with `AND` instead of `OR`.** Rejected: real Tape
  queries mix English and Chinese synonyms (`diary journal 日记`,
  `self-improve 自己改善`, `中文 回答 语言 preference`); `AND` returns zero rows
  on them, while `OR` ranked by BM25 / matched-term count puts multi-term
  matches first and still surfaces synonym hits.
- **Add a vector/embedding store for semantic search.** Rejected per the
  Bitter Lesson analysis (`https://hatchery.build/blog/the-bitter-lesson-for-agent-memory`)
  and `SPEC.md` dependency limits: fixing tokenised FTS5 and rank-preserving
  clipping removes the real failures with SQLite alone.
- **Keep dropping smallest `:id` everywhere in `superchat-view-render`.**
  Rejected: 57.1% top-1 loss on clipped real searches penalised older standing
  knowledge as the Tape grew.

## Consequences

- Multi-word and mixed-length queries (including 2-character Chinese terms)
  match without requiring an exact contiguous phrase, and rank-preserving
  budgeting cut top-1 loss on the 14 clipped real searches from 8/14 to 0/14
  and top-3 loss from 10/14 to 1/14.
- `OR` with common words can include looser tail hits; BM25 / match-count
  ranking and `limit` (default 8) keep the best hits first.
- Multi-term `LIKE` fallback scans `entry` instead of `entry_fts`, which
  stays fast on local personal Tapes (tens of thousands of entries).
- Product total line cap rises from 7300 to 7400 (approved by the person)
  and `spec/L1-memory.md`'s word ceiling rises from 1170 to 1260. L2
  (`superchat-recall.el`) will pass `KEEP-ORDER` for `search` in the next
  layer step.
