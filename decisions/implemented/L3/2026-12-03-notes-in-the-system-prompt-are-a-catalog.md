# Decision: Notes in the system prompt are a one-line catalog

Status: implemented

## Problem

`superchat-context--notes` (`superchat-context.el`) rendered the full text of
the `notes` view for the timeline's scope (which includes `"home"`) up to
2000 characters, dropping entries with the smallest `:id` first.

On 2026-12-03, an offline replay over the person's Tape (7202 entries, 19
active notes totalling 14,911 characters) showed that this broke down in
every scope:

- Two recent `home` notes (`#7162`, 496 chars, and `#6959`, 1566 chars of
  one-off research notes) together exceeded 2000 characters. Because
  `superchat-view-render` dropped smallest `:id` first, only 1 note (`#7162`)
  reached the system prompt in every scope: `home` showed 1/11 (10 dropped),
  `superchat-next` showed 1/14 (13 dropped, hiding every project note), and
  `notes` showed 1/16 (15 dropped, hiding every `notes` note).
- Ephemeral progress and research notes accounted for 56.2% (8383 chars) of
  active note volume and evicted the two most-reused standing notes on the
  Tape (`#219` elfeed, recalled 10 times; `#4328` telega, recalled 5 times).
- On a 10-question cross-session retrieval benchmark drawn from the Tape,
  full-text injection reached 1/10 at 0 hops and 5/10 within 1 hop.

This follows the memory hierarchy in Arjun Kumar's Bitter Lesson for Agent
Memory (`https://hatchery.build/blog/the-bitter-lesson-for-agent-memory`):
keep L0 (zero-hop prompt) small and deliberate (`AGENTS.md`), and use L1 as a
high-scent index into the lossless L2 event log (`Tape`), deferring full
reading to query time, as `superchat-context--skills` already does for
skills.

## Decision

In L3 (`superchat-context.el` and `spec/L3-agent.md`), `superchat-context--notes`
renders active notes of the scope as a one-line L1 catalog, newest first, up
to 2000 characters:

- Header line: `"Notes kept from earlier conversations (read one with recall, view trace or notes):\n"`.
- One line per active note: `"- #ID YYYY-MM-DD TITLE"`, falling back to the
  first line of `:text` cut to 80 characters by `superchat-view-clip` when
  `:title` is empty.
- When over 2000 characters, the oldest lines are dropped and a final line
  `"[N earlier notes left out; search with recall]"` is appended.
- `AGENTS.md` remains the 0-hop L0 hot cache for standing rules; `recall`
  (`view: "notes"` or `"trace"`) continues to return full note text on demand.

## Alternatives considered

- **Raise the 2000-character full-text cap (e.g. to 8000–15000 chars).**
  Rejected: active notes already exceeded 13,000 characters after 20 days of
  use, so raising the cap only delays overflow while spending unneeded input
  tokens on every request.
- **Add an automatic L0 hot-cache eviction policy (ranking notes by access
  frequency or pinning a subset in full text).** Deferred: `AGENTS.md`
  already serves as the 0-hop hot cache for standing rules that must never
  cost a hop, and a separate pinning mechanism adds complexity before the L1
  catalog is tried in practice.
- **Remove notes from the system prompt altogether and rely only on
  `recall`.** Rejected: without L1 information scent in the prompt, fast
  models (`deepseek-flash`, 99.6% of runs on the Tape) do not know an
  environment trap like `#7162` or `#4328` exists on the Tape and fail before
  thinking to search.

## Consequences

- On the person's Tape, all active notes fit well within 2000 characters
  (`home`: 11/11 in 633 chars; `superchat-next`: 14/14 in 854 chars; `notes`:
  16/16 in 938 chars), lifting 0-hop L1 scent on the 10-question benchmark
  from 1/10 to 9/10 without raising any module or word cap.
- Reading a relevant note takes 1 tool round (`recall`) instead of 0 for the
  single newest note that previously fit in the prompt; standing rules needed
  on every turn belong in `AGENTS.md`.
- Information scent depends on clear note titles (0/30 real notes on the Tape
  were untitled).
- `superchat-context.el` stays within its 250-line cap and `spec/L3-agent.md`
  within its 3540-word ceiling.
