<!--
 bbt, the black box tester (https://github.com/LionelDraghi/bbt)
 SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
 SPDX-FileCopyrightText: 2026, Lionel Draghi
-->

# Editor — web implementation

Browser application, served by an embedded gnoga HTTP server and
driven through the webdriver GUI backend (`--backend=webapp`), on the
same architecture as the [Mixer's](../../Mixer/web/README.md).

- builds a `./editor` binary (`alr build`) that serves the page on
  `http://127.0.0.1:8080` (gnoga's `--gnoga-port=<n>` switch overrides
  the port; the serving URL is also printed on the standard error),
- satisfies the [behavior spec](../Editor.md) and its
  [Features](../Editor.md#behavior) chapter: same model, same widget
  naming contract,
- exposes the [widget naming
  contract](../Editor.md#widget-naming-contract) through ARIA: each
  control carries its role and its accessible name, so that the
  accessibility tree a browser computes holds exactly what the
  scenarios target,
- lays the window out as the spec draws it.

## Build and run

```
alr build
./editor             # serves http://127.0.0.1:8080
```

The page assets are served from this directory, next to the binary
(gnoga resolves `html/`, `css/` and `js/` from the executable's
directory): `html/boot.html` is the boot page, `css/style.css` the
styling, `js/boot.js` and `js/jquery.min.js` the gnoga client, taken
from the gnoga crate (`components/basic/js/`).

## What the focus costs

A re-rendering rebuilds the elements, so the browser's focus went
with them: the model holds the focused element's id, every rendering
restores it, and the page reports its native focus changes back
(`onfocus`), which update the model without rendering.

The keys the application owns are `preventDefault`'ed and reported by
the page's keydown listener. Arrow keys are cancelled only inside the
menu bar; in the text field they keep moving the caret. The `I type`
and `I enter` steps are semantic: they set the field's value and
raise the `input` event, without moving the focus.

## Scenarios

The suite is the specification itself: the
[Features](../Editor.md#behavior) chapter holds the scenarios, one
document for the two backends. `make check` runs them with
`--backend=webapp` (add `GUI=1` to follow the run in the interactive
`--gui` debugger window).

The webapp backend implements every step form the specification
uses, and `make check` is green on all its scenarios. The other
toolkit's projection runs the same scenarios with its own backend.

The report lands in `tests/results/` locally, or in
`docs/tests_results/<Platform>/<profile>/` for CI, named after the
application and the backend: `editor_webapp_gui_results.xml` and `.md`.

## Notes for the webdriver backend users

- the app under test is a **server**: the runner launches `./editor`,
  then points the browser at the printed URL (default port 8080); the
  page is the spec's window (G005: the page and its document, the
  document title being `Editor`);
- closing the page does not stop the application: it keeps serving
  until the runner ends the process (G095 leaves windowless
  applications out of the close step's scope);
- a menu's popup, and its items, are in the DOM only while the menu is
  open, like the Mixer's dialog: what a scenario reads is what the page
  shows. The bar entries themselves are always there — they are what
  the launch scenario reads, and what `F10` lands on;
- the dialogs (`Go to Line`, `Open File`, `About`) open above the
  window; their field takes the focus, and `Escape` — not the window's
  accelerators — is what a key means there: `Ctrl+S` while the
  `Go to Line` dialog has the focus does nothing, which is the focus
  dependence the witness exists to show;
- `Quit` closes the page: the server keeps serving, per G095 above;
- the buffer's file is a plain file in the working directory
  (`document.txt` on a fresh app, the loaded file after an Open): the
  scenarios create and read those files with the CLI steps, the
  application writes them — no other persistence.

The backend is configured through the environment (`BBT_WEBAPP_URL`,
`BBT_WEBAPP_DRIVER`, `BBT_WEBAPP_BROWSER`, `BBT_WEBAPP_BROWSER_ARGS`,
`BBT_WEBAPP_HEADLESS`, cf. the
[ToDoMVC web README](../../ToDoMVC/web/README.md#notes-for-the-webdriver-backend-users)).

## Accessibility conventions

A scenario addresses a widget by its **role** and its **accessible
name**, never by a position or a style, so the page states both
explicitly (cf. the spec's
[naming contract](../Editor.md#widget-naming-contract)):

| Widget | Element | Role | Accessible name |
|---|---|---|---|
| window | the document | — (title) | `Editor` |
| menu bar | `div` | `role="menubar"` | `aria-label`: `Main menu` |
| a bar entry | `div` | `role="menuitem"`, `aria-haspopup`, `aria-expanded` | `aria-label`: `File`, `Navigate`, `Help` |
| a menu's popup | `div`, child of its entry | `role="menu"` | `aria-label`: `File`, `Navigate`, `Help` |
| a menu item | `div`, in the popup | `role="menuitem"` | its text (`New`, `Open...`, `Save`, `Quit`, `Go to Line...`, `About`) |
| the document field | `textarea` | `role="textbox"`, `aria-multiline` | `aria-label`: `Text` |
| a dialog | `div` | `role="dialog"` | `aria-label`: `Go to Line`, `Open File`, `About` |
| a dialog field | `input type="text"` | `role="textbox"` | `aria-label`: `Line number`, `File name` |
| dialog buttons | `button type="button"` | `button` (native) | their text (`Go`, `Cancel`, `Open`, `Close`) |
| the status bar | `div` | `role="status"` | `aria-label`: `Status`, its text the content |

Two notes:

- `status`, not `statusbar`: there is no statusbar role in ARIA, and
  the Mixer's status line already uses `status`; the role attribute is
  what the webdriver backend reads, and what a reader gets;
- the bar entries and the menu items carry `tabindex="-1"`: they are
  not tab stops — the focus reaches them through the application
  (F10, the arrows, a click), never by tabbing past the text field,
  which is what the spec's keyboard navigation describes.

## Layout

One page, three horizontal bands (`css/style.css`):

1. the **menu bar**, at the top: the three entries side by side, an
   open menu's popup dropping below its entry;
2. the **document**: the multiline `Text` field, filling the remaining
   space;
3. the **status bar**, the last row of the window: the buffer's file
   name, the caret position, `modified`.

The dialogs open above the window, their box at the top of the
viewport, the focus in their field.
