# GUI features <!-- omit from toc -->

This page specifies the GUI vocabulary of bbt, series `Gnnn`; the
pending vocabulary stays in [proposed](proposed/), tracked by
[specifications.md](specifications.md). Each entry links to the user
story scenarios that exercise it: the stories live in the shared
witness suite
([Apps/ToDoMVC/ToDoMVC.md](../Apps/ToDoMVC/ToDoMVC.md#features)) —
one scenario launches the app once and checks everything the
implemented vocabulary allows, the exercised steps tagged `[Gnnn]`.
The per-step backend status is tracked in the
[GUI capability matrix](gui_matrix.md).

## Contents <!-- omit from toc -->
- [G005 — Launch and window observation](#g005--launch-and-window-observation)
- [G010 — Text content of a window](#g010--text-content-of-a-window)
- [G015 — Button by accessible name, with enabled state](#g015--button-by-accessible-name-with-enabled-state)
- [G020 — Press action on a control](#g020--press-action-on-a-control)
- [G035 — Type text into a field, and enter it](#g035--type-text-into-a-field-and-enter-it)
- [G080 — List structure, with content and emptiness checks](#g080--list-structure-with-content-and-emptiness-checks)
- [G085 — Slider value setting](#g085--slider-value-setting)
- [G095 — Window close and cross-scenario application lifetime](#g095--window-close-and-cross-scenario-application-lifetime)

#### G005 — Launch and window observation

*Source: `examples/reference-scenarios.md` (welcome interface),
milestone 1.*

Need: launch the application under test and observe that a window
exists, optionally by name — no scenario can run without it.

- `When I run <command>`: launch the application under test; a run
  step closes any previous instance first (the relaunch semantics:
  only its own window remains);
- `Then a window appears` / `Then a window named <name> appears`.

Grounding: ARIA has no role for a native top-level window (the root
of the accessibility tree is the document); `window` is therefore a
bbt canonical concept, mapped per backend (Web: the page and its
document; GTK: the window/frame role) — concerns Q001, Q002. It also
fixes the launch/observe boundary between the runner core and a
backend (Q005).

Verified by: every witness story opens with a launch; the suite as
a whole exercises the relaunch semantics, and the two named forms are
exercised by the first scenario of
[editing a task](../Apps/ToDoMVC/ToDoMVC.md#feature-editing-a-task).
Open questions: Q001, Q002.

#### G010 — Text content of a window

*Source: `examples/reference-scenarios.md` (welcome interface),
milestone 1.*

Need: after launch, the first assertion on content — the window
shows the expected text.

- `Then the window contains <text>`: text content assertion, scoped
  to the window.

Grounding: text content is the rendered text of the subtree,
distinct from the accessible name and description computed per
[accname](https://www.w3.org/TR/accname-1.2/); the backend reads the
accessible text of the document subtree, and no DOM or CSS concept
leaks into the scenario. A control is found by name (G015); a text
assertion reads content.

Verified by:
[adding a task](../Apps/ToDoMVC/ToDoMVC.md#feature-adding-a-task): the task
the scenario creates is asserted in the window text, and a task it
never created is asserted absent, the negated form. The footer counter
("3 items left") stays out of the executable subset so far: no story
needs it, and the two lists (G080) carry the same information without
depending on how a toolkit renders a counter.

#### G015 — Button by accessible name, with enabled state

*Source: `examples/reference-scenarios.md` (welcome interface),
milestone 1.*

Need: the first widget lookup — find a control by role and
accessible name, and assert its enabled state.

- `there is a button named <name>`;
- `the <name> region contains the <name> <role>` / `does not
  contain the <name> <role>`: the container-scoped lookup — the
  contained widget is searched in the named container's subtree only,
  which is what lets two regions carry controls with the same
  accessible names, the two channels of a mixing table above all;
- the same scoping as a *clause* on any widget step: `the <name>
  <role> in the <name> region contains <value>`, `I set the <name>
  <role> in the <name> region to <value>`, `I press the <name> <role>
  in the <name> region` — the lookup of the step is restricted to that
  container's subtree, and a container that cannot be found matches
  nothing (a scoped step never falls back to the whole application);
- `the <name> <role> is enabled` / `is disabled`;
- `the <name> <role> is selected` / `is not selected`: the selected
  state, the same step form as the enabled state, the state word
  picking the predicate — the state a choice list item carries, its
  `aria-selected` (G045), and the reason a list of choices is the
  `listbox`/`option` pair of G080 rather than a plain list;
- `the <name> checkbox is checked` / `is not checked`: the same step
  form again, grounded on the ARIA
  [aria-checked](https://www.w3.org/TR/wai-aria-1.2/#aria-checked)
  property of a two-state control (AT-SPI: `STATE_CHECKED`).

Grounding: role
[button](https://www.w3.org/TR/wai-aria-1.2/#button); the name is
computed per accname (the scenario never sees the attribute used);
enabled is the absence of
[aria-disabled](https://www.w3.org/TR/wai-aria-1.2/#aria-disabled),
selected is the
[aria-selected](https://www.w3.org/TR/wai-aria-1.2/#aria-selected) of
the item — the backends read the toolkit's own state (AT-SPI
`STATE_SELECTED`, the Adi2 serialized `selected` flag), never the
attribute —
the vocabulary exposes the user-visible state, not the attribute.
This fixes the lookup key: role + accessible name (concerns Q010 to
Q012), and its scope: the whole application, every window of it, not
the first window alone. A widget living in a dialog — a second
toplevel of the same process, which a confirmation opens — is found
like any other, which is what makes a dialog's own controls
addressable (cf. G025 and the Mixer witness).

The container is a `region`: the named section a designer groups
controls in, grounded on
[ARIA region](https://www.w3.org/TR/wai-aria-1.2/#region) — a landmark
with an accessible name. The backends answer it with what their
toolkit has: the webapp reads the `role="region"` attribute the witness
writes; GTK 4 has no such widget, a plain box being a nameless panel,
so the witness wraps each channel in a `GtkFrame` (its accessible role
is GROUP, which AT-SPI exposes as a `grouping`, named by the frame's
accessible name); adi2 has no section widget either, its boxes being
containers whose label the bridge reports as the node's text. The
region is also the first place where a lookup needs a scope: every
other form resolves against the whole application, this one against a
subtree. The containment form states the structure ("the region holds
such a control"); the clause states which of the same-named controls a
step means ("the level of *that* channel"), which is what a value step
needs — without it, two regions carrying `Volume` leave the second one
unreachable.

Verified by:
[adding a task](../Apps/ToDoMVC/ToDoMVC.md#feature-adding-a-task),
[completing a task](../Apps/ToDoMVC/ToDoMVC.md#feature-completing-a-task),
[editing a task](../Apps/ToDoMVC/ToDoMVC.md#feature-editing-a-task),
the channel regions of the
[applying the levels](../Apps/Mixer/Mixer.md#feature-applying-the-levels)
feature of the [Mixer](../Apps/Mixer/Mixer.md) witness — both channels
holding a `Volume` slider and a `Level` spinbutton, so the container is
what tells them apart —
and the dialog controls of the
[applying the levels](../Apps/Mixer/Mixer.md#feature-applying-the-levels)
feature of the [Mixer](../Apps/Mixer/Mixer.md) witness,
and the selected item of the filter choice list in
[showing the done list](../Apps/ToDoMVC/ToDoMVC.md#feature-showing-the-done-list).
Open questions: Q010, Q011, Q012.

#### G020 — Press action on a control

*Source: `examples/reference-scenarios.md` (continue to login),
milestone 1.*

Need: the first action, from observation to acting on the
application — without one semantic action, nothing can be driven.

- `When I press the <name> button`: semantic activation of a button;
- `When I select the <name> listitem`: selecting an item of a list —
  the todo a scenario then edits or deletes in the ToDoMVC witness;
- `When I press the <name> listitem`: the synonym, same action, same
  rule, for the items a user would rather say they press; the suite
  exercises it once.

Same verb behind the scenes (both set `press`), so a scenario says
what its reader understands: `select` for an item, `press` for a
button. The wording is the user's, not the specification's —
"activate" is jargon, and "press" on a row leaves the gesture open
(pressed while the button is held, released after?), whereas the row
changing colour is exactly what "selected" says.

Grounding: ARIA declares roles, states and properties, never
actions; what maps them onto the platform layer is
[Core-AAM](https://www.w3.org/TR/core-aam-1.2/), the W3C
Accessibility API Mappings — per accessibility API (MSAA/IAccessible2,
UIA, ATK/AT-SPI, macOS AX), each role with its state and property
mapping, and with them the patterns that carry the actions. So there
is no "press" or "select" in ARIA to be conformant with: each backend
maps the verb to its native activation (Web: the element's default
action; GTK/AT-SPI: the `DoAction` interface, and the action named
`select` that a GTK 4 list row exposes; UIA: `Invoke`, or
`SelectionItem` where the widget carries a selection). A device-level
`click` is deliberately kept for a later candidate feature. This is
the first entry in the action tier model (semantic action vs system
input) that the architecture and the CI strategy rely on.

Two things are worth knowing before inventing more verbs:

- *selection is a state in ARIA* — `aria-selected`, on `gridcell`,
  `option`, `row` and `tab`, inherited into `columnheader`,
  `rowheader` and `treeitem`; a `list`/`listitem` pair is a static
  list, and the selectable collection of the Authoring Practices is
  `listbox`/`option` (or `grid`/`row`). A `listitem` therefore
  carries no state a backend could assert, which is why `select`
  here is a wording, not a check — the state predicate is G045's
  (`is selected`), and the witness may have to expose a
  `listbox`/`option` pair for the selection to be ARIA-visible;
- *the platform layer separates the two actions*: the UIA
  `SelectionItem` pattern (`Select`, `IsSelected`) against the
  `Invoke` pattern, the AT-SPI `Selection` interface and the action
  named `select` of a GTK 4 list row, against `DoAction` on a
  button; the "activate" of the Authoring Practices is the default
  action of the widget, whatever the pattern behind it.

Verified by:
[adding a task](../Apps/ToDoMVC/ToDoMVC.md#feature-adding-a-task),
[completing a task](../Apps/ToDoMVC/ToDoMVC.md#feature-completing-a-task),
[editing a task](../Apps/ToDoMVC/ToDoMVC.md#feature-editing-a-task)
(the item selected in every scenario, plus the one `press` of the
synonym). Open questions: Q008 (automatic fallback between action
levels).

#### G035 — Type text into a field, and enter it

*Source: ARIA 1.2 value roles.*

Need: observing fields is not enough — scenarios must set text
values, and commit them the way a user commits them.

- `When I type <text> into the <name> textbox`: a semantic value set
  (the ARIA textbox accessible value; AT-SPI: the EditableText
  SetTextContents), with **no validation side effect**;
- `When I enter <text> into the <name> textbox`: the same value set,
  followed by the validation — the A290 CLI rule (`enter` = `type` +
  line terminator) carried over to the GUI.

The commit **cannot** be the AT-SPI `activate` action, a silent
no-op on GTK 4 (dispatched to `gtk_widget_activate`, result
discarded; `GtkEntry` sets no activation signal), nor a keyboard
synthesis alone: on a Wayland desktop, the synthesized `Return`
reaches the compositor's focused window, not the application of the
step. The carrier is therefore the application's first, the
backend's second: a field that exposes the commit as an action of
its own — `submit`, the same one its Return handling runs, in an
action group of the widget or of the box grouping it (the GTK 4
bridge exposes a group's actions on boxes, not on entries) — is
committed through it, a semantic activation delivered whatever the
windowing stack; a field that exposes none gets the `Return`
keyboard synthesis, whose carrier is a backend design choice,
decided per windowing stack. Typing targets role textbox; the
spinbutton stays proposed (G090), and the slider is G085's — its
value set is a step of its own, not a typing.

Verified by:
[adding a task](../Apps/ToDoMVC/ToDoMVC.md#feature-adding-a-task)
(its `type` and `enter` steps). Open questions: Q018 (UTF-8, IME for
non ASCII entries); upstream report of the GTK no-op `activate`
action.

#### G080 — List structure, with content and emptiness checks

*Source: ToDoMVC witness design session (2026), milestone 1.*

Need: verify structured collections (task lists, result tables) by
role and accessible name — without it, a filled "To do" or "Done"
list is indistinguishable from stray labels in the window text.

    - Then there is a list named `To do`
    - Then the `To do` list is empty
    - And the `To do` list has `3` items
    - And the `To do` list contains `Buy milk`
    - And the `Done` list does not contain `Buy milk`

- `there is a <name> list`: the role-word form of `there is a <role>
  named <name>` — it reuses the same lookup machinery;
- `the <name> <role> is empty`: nothing to see, in the role's own
  terms — no text for a `textbox` or a `listitem`, no item for a
  `list`, whatever else the widget may hold: a `textbox` decorated
  with a clear button, or a container keeping invisible placeholder
  children, is still empty for the user;
- `the <name> <role> contains <text>`: rendered text in the widget
  subtree, the negated form reporting the inverted check;
- `the <name> <role> has <n> items`: the child count of the accessor
  (AT-SPI child count; ARIA has no list size property, its
  `aria-setsize` is carried by each item);
- the `is empty` and `contains` forms are the first GUI steps with
  the widget in the subject phrase (like "the `Edit` button is
  disabled"): the widget name comes from the subject, the
  expectation from the object.

Grounding: roles
[list](https://www.w3.org/TR/wai-aria-1.2/#list) and
[listitem](https://www.w3.org/TR/wai-aria-1.2/#listitem), and their
choice-list counterparts
[listbox](https://www.w3.org/TR/wai-aria-1.2/#listbox) and
[option](https://www.w3.org/TR/wai-aria-1.2/#option) — the same
structure and the same lookup, the items carrying the selected state
(G015) a plain `listitem` does not have. GTK 4 maps
GtkListBox to AT-SPI role list (31), rows to list item (32), the row
content to the row label's accessible name — the backend walks that same structure
for both pairs, and a web page names its own roles
(`role="listbox"`, `role="option"`), the DOM mapping reading them as
they are.

Verified by:
[adding a task](../Apps/ToDoMVC/ToDoMVC.md#feature-adding-a-task),
[completing a task](../Apps/ToDoMVC/ToDoMVC.md#feature-completing-a-task)
(the two witness lists, "To do" and "Done", are the fixture), and the
`Show Done List`
control of
[showing the done list](../Apps/ToDoMVC/ToDoMVC.md#feature-showing-the-done-list).
Open questions: Q013 (the deadlines are shared, the same as the window
checks); and the implementation gap below.

`is empty` is a user-facing statement, not a count of children: the
emptiness is the one of the role at hand — the least surprise for a
human reader. A `textbox` holding no text is empty, even when it
also exposes a button in its corner; a `list` with no item is empty,
whatever the toolkit keeps under the widget; a `button` is neither
empty nor full of anything, it is named, so the qualifier means
nothing there.

Decided (Editor witness design session, 2026): the semantics are per
role family — the field family (`textbox`) reads its value, the list
family (`list`, `listbox`) its items, and a (qualifier, role) pair
that means nothing fails with a diagnostic instead of answering. The
dispatcher in the core carries the family map and raises that
diagnostic; the webapp backend reads the DOM value, the gtk4 backend
the widget's own AT-SPI Text interface, the adi2 backend the bridge's
Text member (a label overlay is not the value). Only the two witness
lists and the Editor's field exercise it so far (cf.
[gui_matrix.md](gui_matrix.md#roles)).

#### G085 — Slider value setting

*Source: the [Mixer](../Apps/Mixer/Mixer.md) witness, milestone 2 —
the app's second increment.*

Need: the vocabulary had no way to set a value. Setting it
semantically — a value, never a mouse drag or key sequence — keeps
scenarios in the black box register of the GUI vocabulary, the same
register as the press and the type steps.

    - When I set the `Volume` slider to `7`

The set is a semantic value change: exactly what the widget's value
interface exposes (AT-SPI `Value`, ARIA
[aria-valuenow](https://www.w3.org/TR/wai-aria-1.2/#aria-valuenow)),
carried out by the widget itself — the value-changed emission, the
label refresh and the model update are the application's own reaction
to the change, not steps of the scenario. Reading a value back is
covered by the widget content checks: the step
`the `Volume` slider contains `7`` reads the same interface, so the
two projections of the level — the slider and the spinbutton, over
the same model value — are asserted the same way.

Grounding: role
[slider](https://www.w3.org/TR/wai-aria-1.2/#slider); the value is
[aria-valuenow](https://www.w3.org/TR/wai-aria-1.2/#aria-valuenow)
(with `aria-valuemin`, `aria-valuemax`, `aria-orientation` as
context), the AT-SPI `Value` interface (ATK
[value](https://docs.gtk.org/atk/iface.Value.html) on GTK 4: the
widget the backend drives carries its own range, and a set beyond it
is the toolkit's clamp, a fact a read-back shows, not a step error).
The arrows of the keyboard move the level by one step: an arrow key
on the focused slider is a user move, the tier the system input
belongs to (S001) — the backend synthesizes nothing for it.

Verified by: the
[moving the volume with the slider](../Apps/Mixer/Mixer.md#feature-moving-the-volume-with-the-slider)
feature of the [Mixer](../Apps/Mixer/Mixer.md) witness: the set of
`Volume` to `7`, the value-changed reaction of the app (its level
label refreshed, the model updated), and the read-back
`the window contains "Bass — level 7"`. The `Bass` channel carries
the witness slider; the web and adi2 projections have no such widget
yet (cf. the [proposal](mixer_witness_app.md) and
[gui_matrix.md](gui_matrix.md#roles)).

#### G095 — Window close and cross-scenario application lifetime

Need: killing the application at every scenario boundary makes
stories slow (a full launch plus a GTK accessibility registration
per scenario) and breaks chaining — the scenarios of one document
share one instance, closed explicitly by the story itself.

- `When I close the window`: close the application's only window;
  the step refuses (diagnostic) if the application exposes several,
  since the name disambiguates;
- `When I close the <title> window`;
- both forms are accepted in the `Then` phase as well: a story that
  ends with the close writes `Then I close the window`, the step
  reading as the story's epilogue rather than as an action still
  under test. The two phases run the same close, and the reports show
  the step as written.

Lifetime (runner level): `When I run` still closes any previous
instance first (the G005 relaunch semantics); the runner no longer
shuts the application down at scenario boundaries — one scenario and
the next observe the same instance; the end-of-run shutdown remains
the safety net. A story closes its windows explicitly, normally at
the end of the last scenario of its document.

Close (backend level): resolve the target window accessible (by
title, or the application's only showing frame — a window being
destroyed is unmapped before it leaves the tree, so the SHOWING state
tells it from a live one, and a story that dismisses a dialog can
still close the application's window by the plain form), trigger the
AT-SPI action
named `window.close` — by name, never by index, the window action
set being toolkit-version dependent — wait for the window to leave
the accessibility tree within the harness deadline, and reap the
process if the application ends with its window; a stack with no
close action, or a refused one, gets the process-level fallback,
reported. The close is graceful: the application's own close path
runs, persistence hooks included.

Verified by: the `close the window` steps closing every witness
story, the by-title form closing the last scenario of
[editing a task](../Apps/ToDoMVC/ToDoMVC.md#feature-editing-a-task),
and the chained scenarios of
[adding a task](../Apps/ToDoMVC/ToDoMVC.md#feature-adding-a-task)
(several scenarios on one launch, cross-scenario lifetime).

Open questions: close with no such window is an error — the step
waits and verifies, a reverse `the <title> window is closed`
assertion is deferred; an application that survives its last window
(windowless main loop) is out of the step's scope, it closes
windows, not applications; whether a document-boundary safety net
is needed before the end-of-run one.
