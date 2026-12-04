# Decision: Notes separate evidence sources from replacement and retirement

Status: implemented

## Problem

`SPEC.md` previously treated a `note` listed in a later `note`'s `:refs` as
corrected by it and left out of the `notes` view (`superchat-view--notes`).
The `note` tool (`superchat-recall.el`) exposed only one parameter, `sources`,
for both evidence citations and replacement targets.

On 2026-12-03, an audit of all 30 notes on the person's Tape found 11
note-to-note `:refs` edges, of which 6 (54.5%) were accidental collateral
deletions (including 2 cross-scope replacements and a 4-note chain
`#1404` → `#1943` → `#2032` → `#2398` hiding three unrelated standing rules).
There was also no way to retire a stale note (such as `#3699` or completed
progress logs like `#6175`) without fabricating a replacement note.

## Decision

Across L0/L1 (`SPEC.md`, `spec/L1-memory.md`, `superchat-view.el`) and L2
(`spec/L2-capabilities.md`, `superchat-recall.el`):

- **`:refs` is evidence only.** Citing an earlier note in `:refs` records
  provenance and never hides or replaces it.
- **Explicit `:replaces` and `:retire` in `:data`.**
  - `:replaces IDS` supersedes those same-scope notes in `superchat-view--notes`.
  - `:retire t` with `:replaces IDS` retires those notes without keeping the
    retiring entry active in `notes` (analogous to `timer`'s `:cancel t`).
- **`note` tool (`superchat-recall.el`).** `sources` stays evidence-only;
  optional `replaces` validates that every id is an existing `note` of the
  same scope; optional `retire` retires `replaces` with `:title` optional.
- **No legacy branch.** `superchat-view--notes` reads only `:replaces` and
  `:retire` in `:data`.

## Alternatives considered

- **Keep `:refs` for replacement and tighten the tool description.** Rejected:
  the previous description already warned *"cite a note only to correct it or
  merge it"*, yet 54.5% of edges were accidental deletions.
- **Allow cross-scope replacement.** Rejected: project runs must not silently
  delete user-level `"home"` notes.
- **Add a separate `retire_note` tool.** Rejected per `SPEC.md` rule 10: an
  optional `retire` flag on `note` keeps one tool for note writes.

## Consequences

- Citing a note as evidence never deletes it; cross-scope or non-note
  `replaces` signals an error immediately.
- Stale or completed progress notes can be retired cleanly while keeping the
  Tape append-only.
- On an existing Tape, previously hidden notes resurface once until truly
  obsolete ones are retired with `retire: true`.
- `superchat-view.el` and `superchat-recall.el` stay well within their file
  caps.
