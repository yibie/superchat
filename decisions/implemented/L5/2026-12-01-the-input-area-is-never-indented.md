# Decision: The input area is never indented

Status: implemented

## Problem

The chat buffer is an Org buffer, and a person who uses `org-indent-mode`
has it there too. It indents every line by the depth of the heading above
it, and the separator, the prompt and the input are below the last heading
of the last turn. So they moved: four columns after a turn that ended under
`** Answer`, six after one that ended deeper. The waiting line above the
separator, an overlay's `before-string`, kept its own column, so the two no
longer lined up. The separator was 40 `─`, half of a 71-column window. The
person found it ugly and never in the same place.

## Decision

- From the separator to the end of the buffer an overlay sets
  `line-prefix` and `wrap-prefix` to the empty string. An overlay's property
  wins over the text property `org-indent-mode` puts there, so the
  separator, the prompt, the input and the waiting line start at the left
  margin whatever the heading above. The overlay advances at its front, so
  a turn drawn at the separator stays outside it, and at its rear, so what
  is typed is inside.
- The separator is one `─` in the text, shown through a second overlay as a
  space stretched to the right edge (`(space :align-to (- right 1))`) in
  `shadow` with a strike-through: a line as wide as the window, which follows
  its width without being drawn again.
- `spec/L5-interface.md`: the separator is as wide as the window and,
  with the prompt, never indented.

## Alternatives considered

- A `line-prefix` text property on the separator and the prompt. Not taken:
  `org-indent-mode` puts its own text property on every line and would
  overwrite it.
- A thin overline in place of the `─` line. Offered to the person, who did
  not choose; the strike-through keeps the look the separator had.

## Consequences

- `superchat-chat.el` grows by 14 lines.
- A test checks the empty prefixes at the separator, the prompt and typed
  input, and the stretched separator.
- What the overlays look like is checked by eye: tests run in batch, with
  no display.
