<!--
 bbt, the black box tester (https://github.com/LionelDraghi/bbt)
 SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
 SPDX-FileCopyrightText: 2026 Lionel Draghi
-->

# Mixer — web implementation

Browser application, served by an embedded gnoga HTTP server and
driven through the webdriver GUI backend (`--backend=webapp`).

- builds a `./mixer` binary (`alr build`) that serves the page on
  `http://127.0.0.1:8080` (gnoga's `--gnoga-port=<n>` switch overrides
  the port; the serving URL is also printed on the standard error),
- satisfies the [behavior spec](../Mixer.md) and its
  [Features](../Mixer.md#features) chapter, with the same model, the
  same widget naming contract and the same storage format as the
  [GTK 4 implementation](../gtk4/README.md),
- exposes the [widget naming
  contract](../Mixer.md#widget-naming-contract) through ARIA: each
  control carries its role and its accessible name, so that the
  accessibility tree a browser computes holds exactly what the
  scenarios target (cf.
  [Accessibility conventions](#accessibility-conventions) below),
- lays the window out as the spec draws it (cf.
  [Layout](#layout) below).

## Build and run

```
alr build
./mixer              # serves http://127.0.0.1:8080
```

The page assets are served from this directory, next to the binary
(gnoga resolves `html/`, `css/` and `js/` from the executable's
directory): `html/boot.html` is the boot page, `css/style.css` the
styling, `js/boot.js` and `js/jquery.min.js` the gnoga client, taken
from the gnoga crate (`components/basic/js/`).

The boot page holds nothing but the page's root: the application
renders the window into it as soon as it is attached to the page, and
renders it again on every model change. A control therefore exists
only when the message it sends has a route back to the model — gnoga
hands a connection over a moment after the document is served, and a
control shown before that moment would take the user's move and apply
it late, after the step that made it.

## Scenarios

The suite is the specification itself: the
[Features](../Mixer.md#features) chapter holds the scenarios, one
document for the three backends. `make check` runs them with
`--backend=webapp` (add `GUI=1` to follow the run in the interactive
`--gui` debugger window).

The report lands next to the CLI suites' and the other witnesses', in
`docs/tests_results/<Platform>/<profile>/`, named after the
application and the backend: `mixer_webapp_gui_results.xml` and `.md`.

## What is implemented

The spec's first three increments: the window with the `Apply` control
and the `Confirm` dialog (increment 1), the level exposed twice — the
`Volume` slider (G085) and the `Level` spinbutton (G090), the pointer
and typed projections of one model value — and the two choice lists,
the `Presets` listbox and the solo group, with the status line that
carries the confirmation's outcome.

The model is the two levels, the solo option and the announced status,
and it is persisted to `mixer.state` when the confirmation is
accepted. The mute toggle is not there yet: it carries a state no step
of the Features chapter reads, and waits for the widget-state
vocabulary ([G045](../../../docs/proposed/G045_widget_states.md)), as
it does in the GTK 4 witness.

## Notes for the webdriver backend users

- the app under test is a **server**: the runner launches `./mixer`,
  then points the browser at the printed URL (default port 8080); the
  page is the spec's window (G005: the page and its document, the
  document title being `Mixer`);
- closing the page does not stop the application: it keeps serving
  until the runner ends the process (G095 leaves windowless
  applications out of the close step's scope);
- **both channels carry the same accessible names** — `Volume`,
  `Level`, `Mute` are the contract's names, the region scopes them —
  so a lookup by role and name resolves the first one in tree order,
  the `Bass` channel's. A scenario that means the other channel scopes
  its lookup: `the `Treble` region contains the `Volume` slider` for
  the structure, and `the `Volume` slider in the `Treble` region
  contains `8`` — the scope clause — for a value read or set, both
  searching the region's DOM subtree only (G015);
- `Apply` opens the `Confirm` dialog and writes nothing: `OK` persists
  the model and announces `Levels applied`, `Cancel` closes the dialog
  and leaves the model as it was, so an unconfirmed change is lost;
- a level typed out of range (or not a number) is refused: the model
  keeps its value and the status line says `Level out of range`;
- the presets are `Flat` (both 5), `Vocal` (3 and 8, the treble
  channel favored — the spec states the favor, not the pair) and
  `Loud` (both 10); exactly one option carries `aria-selected="true"`,
  the preset the channels currently match, or none;
- the solo group is one exclusive choice over `Bass`, `Treble` and
  `None`, each option carrying its `aria-checked`.

The backend is configured through the environment (`BBT_WEBAPP_URL`,
`BBT_WEBAPP_DRIVER`, `BBT_WEBAPP_BROWSER`, `BBT_WEBAPP_BROWSER_ARGS`,
`BBT_WEBAPP_HEADLESS`, cf. the
[ToDoMVC web README](../../ToDoMVC/web/README.md#notes-for-the-webdriver-backend-users)).
A browser that inherits an incompatible `LD_LIBRARY_PATH` refuses to
start; the driver then reports `Chrome instance exited`.

## Accessibility conventions

A scenario addresses a widget by its **role** and its **accessible
name**, never by a position or a style, so the page states both
explicitly (cf. the spec's
[naming contract](../Mixer.md#widget-naming-contract)):

| Widget | Element | Role | Accessible name |
|---|---|---|---|
| window | the document | — (title) | `Mixer` |
| a channel group | `div` | `role="region"` | `aria-label`: `Bass`, `Treble` |
| `Volume` | `input type="range"` | `role="slider"` | `aria-label` |
| `Level` | `input type="number"` | `role="spinbutton"` | `aria-label` |
| the level readout | `span` | — (not addressed) | the level, beside the controls |
| `Presets` | `div` | `role="listbox"` | `aria-label` |
| a preset | `div` | `role="option"` | its text (`Flat`, `Vocal`, `Loud`), `aria-selected` |
| a solo option | `input type="radio"` | `role="radio"` | `aria-label` (`Bass`, `Treble`, `None`), `aria-checked` |
| `Apply`, `OK`, `Cancel` | `button type="button"` | `button` (native) | their text |
| `Confirm` | `div` | `role="dialog"` | `aria-label` |
| the status line | `div` | `role="status"` | its text |

Two conventions follow, and a scenario relies on both:

- the *state* is stated, never implied: the options carry their
  `aria-selected`, the solo options their `aria-checked`, so an
  observer reads the state and not a colour;
- a valued widget carries no text of its own — its `value` is what the
  vocabulary reads and sets — and the level shows beside it, so the
  level needs no label of its own.

The page's controls carry their own action: each one sends a message to
the application over the page's websocket (gnoga's message format,
`<uid>|<action>|<argument>`), the argument being the channel name and
the level, the preset or the solo option the control carries, encoded
by the page. The application then renders the page again, from the new
model, in one step.

## Layout

One page, three horizontal bands (`css/style.css`):

1. the **channel row**, at the top: the two regions side by side,
   `Bass` on the left, `Treble` on the right, each framed and titled,
   with its vertical `Volume` slider and the level shown beside it,
   then its `Level` spinbutton;
2. the **choice lists**: the `Presets` listbox, its options in a row,
   then the solo group, the checked option marked;
3. the `Apply` control, then the **status line**, the last row of the
   window.

`Confirm` is not part of the window: it opens above it when `Apply` is
pressed, holding its `OK` and `Cancel` buttons.

The page keeps the width its content asks for — two region boxes and
their controls — and a wider browser window centres it instead of
stretching it: a mixing table is not a poster, and a slider dragged
across half a metre of screen is as ugly as it is unusable. The height
stays the window's, so the status line remains the last row of the
window whatever the level.

## Persistence

State file `mixer.state` in the current directory, one line per fact:

- `C <channel> <level>`: a channel's level, `Bass` and `Treble`;
- `M <channel>`: a muted channel, absent when unmuted (not written
  yet: the mute toggle waits for G045);
- `S <option>`: the solo option, `none` for the released state.

It is written when the confirmation is accepted, never on exit: an
unconfirmed change is lost, and a restart shows the last accepted
model. `make clean` removes it, like the build residues.
