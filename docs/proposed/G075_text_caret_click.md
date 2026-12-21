# G075 — Positioned text click <!-- omit from toc -->

Source: design discussion with the project owner (2026): simulating a
user click at a text position, to drive the caret and the focus.

## Need

Scenarios must be able to drive a text field the way a user does:
click at a position in the text, which natively gives the field the
focus and moves the caret there, then type or enter text inserted at
that caret. Today no step does this: `I type` / `I enter` (G035) set
the value semantically without moving the focus, and no step gives
the focus back to a text field once a menu or a dialog has moved it
away. Inserting text at a chosen caret position — a line inserted
between two others, text edited at a chosen column of a single-line
entry — is not expressible.

## Vocabulary

- ``When I click in the <name> textbox at line <L> column <C>``:
  multiline field, the caret goes to line L, column C;
- ``When I click in the <name> textbox at column <C>``: single-line
  field, the caret goes to character column C (1-based: column 1 is
  before the first character).

Both give the field the focus, as a real click does. The exact
wording is fixed with the grammar change, not before it.

## Grounding

The step expresses a pointer interaction, not an ARIA convention:
ARIA defines roles, states and keyboard patterns, and no positioned
click. A click at a text position is a native pointer interaction of
every toolkit (GTK, DOM, Adi2), and its effects — focus and caret
position — are native too. The step says what the user does, not how
the backend simulates it: no pixel coordinates, no windowing call.

## Scope

- Multiline and single-line text fields (`textbox` role);
- caret-driven editing through the existing `I type` / `I enter`
  steps (G035), and caret assertions through the application's own
  caret display when it has one;
- keyboard text navigation (Ctrl+arrows, Home, End…) as subsequent
  native steps, noted by the owner for when this lands.

## Non-goals

- Pixel-based mouse simulation (screen coordinates): windowing-
  dependent and silent on Wayland;
- text selection by drag;
- any change to the semantics of `I type` / `I enter`.

## Backend constraints

- webapp: native — `focus()` and `setSelectionRange()` on the
  textarea or input; the web witness reports the caret position back
  to its model so that a caret display follows;
- gtk4: AT-SPI can neither set a text widget's caret nor force the
  focus (`GrabFocus` refused, measured); XTest mouse synthesis works
  on X11 only. A witness-side carrier action is needed, with a channel
  for the position parameter (`DoAction` carries none) — the design
  point to settle at implementation;
- adi2: to be studied.

## Scenarios

Illustrative: the click step does not exist yet, so these scenarios
cannot run. Caret positions are to be confirmed at implementation.

```markdown
## Scenario: a line inserted between two lines

- When I run `./editor`
- Then a window named `Editor` appears
- When I type the following into the `Text` textbox
~~~
line 1
line 2
line 3
~~~
- When I click in the `Text` textbox at line `2` column `1`
- And I type `inserted` into the `Text` textbox
- And I press the key `Enter`
- Then the `Text` textbox contains `inserted`
- And the `Status` status contains `Ln 3, Col 1`
```

A single-line entry, edited at a column:

```markdown
## Scenario: text edited at a column of a single-line entry

- When I run `./editor`
- Then a window named `Editor` appears
- When I press the key combination `Ctrl+G`
- Then a `Go to Line` dialog eventually appears
- When I type `123` into the `Line number` textbox
- And I click in the `Line number` textbox at column `2`
- And I type `9` into the `Line number` textbox
- Then the `Line number` textbox contains `1923`
```

## Open questions

- The exact caret positions asserted by the illustrative scenarios,
  to be confirmed at implementation;
- The gtk4 position channel of the carrier action;
- The step wording, fixed with the grammar change.
