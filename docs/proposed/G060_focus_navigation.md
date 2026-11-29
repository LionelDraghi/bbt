# G060 — Focus and keyboard navigation <!-- omit from toc -->

Source: ARIA 1.2 (focus management practices); roadmap phase 1
Milestone: 2 — wider ARIA vocabulary (Web)

## Need

A single focus assertion exists since
[G030](G030_text_fields_focus.md). Real dialogs move focus: initial
focus, Tab order, focus traps, composite widgets driven by arrows.
Scenarios must observe and assert that movement, and drive it from
the keyboard.

## Vocabulary

- `When I press the key <key>`: single-key keyboard input, distinct
  from typing into a field (G035) and from a semantic press (G020);
- `the focus stays within the <name> dialog`: containment assertion.

## Grounding

Focus is platform state, not an ARIA property; ARIA governs what
should be focusable and composite-widget patterns such as
[aria-activedescendant](https://www.w3.org/TR/wai-aria-1.2/#aria-activedescendant)
(combobox, listbox). The backend observes focus events where the
platform provides them, polls otherwise.

## Design notes

- The position of the focus is G030's assertion; its movement is this
  proposal's. No second form reads the position here: a scenario
  asserts where the focus is with G030's step, and asserts here only
  where it goes.
- First keyboard input: this is where the action-tier model
  ([S001](../specifications.md#s001--action-provenance)) becomes
  observable, keyboard input being a system-input tier action, as the
  `Return` synthesis of G035 already is, and where the CI profiles
  start to differ.
- Grammar constraint: `press` already carries the semantic activation
  (`I press the <name> <role>`, G020), so the keyboard step needs a
  surface form the parser cannot confuse with it. The `key` token in
  the object position is the candidate; the exact wording is fixed
  with the grammar change, not before it.

## Open questions

- Q008, Q014.
- The keyboard step wording, under the `press` ambiguity above.
