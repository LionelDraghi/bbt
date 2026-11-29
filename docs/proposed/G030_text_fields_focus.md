# G030 — Text fields and focus <!-- omit from toc -->

Source: `examples/reference-scenarios.md` (continue to login, validation failure)
Milestone: 1 — minimal loop (Web)

## Need

Forms are the second most basic GUI pattern: text entry fields, and
the focus that says where the next input goes. A scenario asserts the
presence of a text field by name and checks which control has focus.

## Vocabulary

- `the dialog contains a textbox named <name>`;
- `the focus is on the <name> <role>`.

## Grounding

- Role [textbox](https://www.w3.org/TR/wai-aria-1.2/#textbox); a
  multiline field is the same role with
  [aria-multiline](https://www.w3.org/TR/wai-aria-1.2/#aria-multiline)
  — one role, one vocabulary entry.
- Focus is not an ARIA concept: it comes from the platform focus
  state and events.

## Design notes

- One focus spelling, from the start. The assertion is
  `the focus is on the <name> <role>`, never a textbox-specific
  `the <name> textbox has focus`: the general form costs one rule
  cell more in this milestone, and spares the second spelling that
  [G060](G060_focus_navigation.md) would otherwise generalize,
  deprecate, or keep forever as a synonym. G060 asserts no focus of
  its own: it starts from this one, and adds movement, containment
  and keyboard input.
- The presence item needs no rule of its own: the generic role + name
  lookup (`there is a <role> named <name>`, cf. G015 and the
  role-word forms of G080) already answers it. What the wording above
  adds is the dialog scoping, which the open questions keep under
  review.
- Observation model: focus is the first state a scenario observes
  that changes with no action of the scenario's own.

## Open questions

- Does a dialog-scoped presence form earn a rule of its own, given
  the generic lookup?
