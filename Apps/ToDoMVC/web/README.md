<!--
 bbt, the black box tester (https://github.com/LionelDraghi/bbt)
 SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
 SPDX-FileCopyrightText: 2026 Lionel Draghi
-->

# ToDoMVC — web implementation

Browser application, served by an embedded gnoga HTTP server and
driven through the webdriver GUI backend (`--backend=webapp`).

- builds a `./todomvc` binary (`alr build`) that serves the page on
  `http://127.0.0.1:8080` (gnoga's `--gnoga-port=<n>` switch
  overrides the port; the serving URL is also printed on the
  standard error),
- satisfies the [behavior spec](../ToDoMVC.md) and its
  [witness stories](../ToDoMVC.md#features), with the same model, the same
  widget naming contract and the same storage format as the
  [GTK 4 implementation](../gtk4/README.md),
- exposes the [widget naming
  contract](../ToDoMVC.md#widget-naming-contract) through ARIA: each
  control carries its role and its accessible name, so that the
  accessibility tree holds exactly what the scenarios target (cf.
  [Accessibility conventions](#accessibility-conventions) below);
- lays the window out as the spec draws it (cf.
  [Layout](#layout) below).

## The test chain

```mermaid
%%{init: {'theme':'base'}}%%
flowchart TB
    scen["scenario document<br/>ToDoMVC.md, Features chapter<br/>(shared stories, [Gnnn] steps)"]
    bbt["bbt core<br/>grammar, runner, driver"]
    subgraph backend["bbt_webapp (backends/webapp)"]
        prim["BBT.Backends.Webapp<br/>GUI primitives, bounded polling"]
        wd["Webapp.WebDriver<br/>W3C session, protocol calls"]
        http["Webapp.Http<br/>HTTP/1.1 client (GNAT.Sockets)"]
        dom["Webapp.Dom<br/>role + accessible name scripts"]
    end
    driver["chromedriver<br/>W3C WebDriver server<br/>127.0.0.1:9515-9595"]
    browser["chromium<br/>headless by default"]
    subgraph aut["application under test"]
        app["todomvc<br/>gnoga server, 127.0.0.1:8080"]
        page["page: html / css / js<br/>ARIA roles and names"]
        served["html/state.js<br/>the page, written from the model"]
        state[("todos.state<br/>persisted model")]
    end

    scen --> bbt
    bbt -- "exec, --backend=webapp" --> prim
    prim --> wd
    wd --> http
    http -- "HTTP + JSON" --> driver
    driver -- "W3C WebDriver" --> browser
    prim -. "builds the scripts" .-> dom
    prim -- "spawn, wait for the url" --> app
    dom -- "JS run in the page" --> browser
    browser -- "page, then websocket" --> app
    app --> page
    app --> served
    served -- "loaded by the boot page" --> browser
    app --- state
```

| Component | Role | Where |
|---|---|---|
| `bbt` core | parses the documents, runs the steps, dispatches the GUI primitives | repository root |
| `bbt_webapp` | the backend: `Launch`, `Window_Appears`, `Press_Widget`, `Type_Into`, `Enter_Into`, ... on the page, with its own HTTP/JSON to the driver | [backends/webapp](../../../backends/webapp) |
| `chromedriver` | the W3C WebDriver implementation: launches and steers the browser | `PATH` |
| the browser | renders the page, runs the DOM scripts, dispatches the clicks and keys | `PATH` |
| `todomvc` | the witness application: serves the page, owns the model and the state file | this directory |

Nothing between the backend and the browser is bbt-specific: the
vocabulary's "window" is the page (G005), its role + accessible name
lookups are computed on the DOM (G015), and the commands reach the
browser through the driver — no accessibility bus is involved.

## Build and run

```
alr build
./todomvc            # serves http://127.0.0.1:8080
```

The page assets are served from this directory, next to the binary
(gnoga resolves `html/`, `css/` and `js/` from the executable's
directory): `html/boot.html` is the boot page, `css/style.css` the
styling, `js/boot.js` and `js/jquery.min.js` the gnoga client, taken
from the gnoga crate (`components/basic/js/`).

`html/state.js` is **generated**: the application writes the page as
it stands — the same markup it renders over the websocket — into it on
start-up and on every model change, and the boot page runs it while
the document is parsed. A browser therefore shows the application's
state as soon as the document is loaded, before the application is
even attached to it; no observer ever reads a page that is still being
built. `make clean` removes it, like the `todos.state` run residue.

## Scenarios

The suite is the specification itself: the Features chapter of
`../ToDoMVC.md` holds the scenarios, one document for the three
backends. `make check` runs it with `--backend=webapp`.

## Notes for the webdriver backend users

- the app under test is a **server**: the runner launches
  `./todomvc`, then points the browser at the printed URL (default
  port 8080); the page is the spec's window (G005: the page and its
  document, the document title being `ToDoMVC`);
- closing the page does not stop the application: it keeps serving
  until the runner ends the process (G095 leaves windowless
  applications out of the close step's scope);
- the todo rows are `listitem` elements named with the todo title:
  activating one (a click on the item) selects the todo;
- the edit input (`Edit todo`) only exists while an edition is open:
  validating it (Enter) and leaving it both commit the edition, as
  does selecting another todo;
- the roles, the names and the states a scenario reads are the ones of
  [Accessibility conventions](#accessibility-conventions) above; the
  counter lives in the status bar (`#status`), the last row of the
  page.

The backend is configured through the environment:

| Variable | Meaning | Default |
|---|---|---|
| `BBT_WEBAPP_URL` | the page the backend navigates to, and waits for | `http://127.0.0.1:8080` |
| `BBT_WEBAPP_DRIVER` | the driver executable | `chromedriver` in the `PATH` |
| `BBT_WEBAPP_BROWSER` | the browser binary the driver launches | first of `chromium`, `chromium-browser`, `google-chrome`, `chrome` in the `PATH` |
| `BBT_WEBAPP_BROWSER_ARGS` | extra browser arguments, blank separated | none |
| `BBT_WEBAPP_HEADLESS` | `0` shows the browser window | headless |

`--no-sandbox` is the usual `BBT_WEBAPP_BROWSER_ARGS` value when the
suite runs as root (containers, CI).

## Accessibility conventions

A scenario addresses a widget by its **role** and its **accessible
name**, never by a position or a style, so the page states both
explicitly (cf. the spec's
[naming contract](../ToDoMVC.md#widget-naming-contract)):

| Widget | Element | Role | Accessible name |
|---|---|---|---|
| window | the document | — (title) | `ToDoMVC` |
| `New task` | `input type="text"` | `textbox` (native) | `aria-label` |
| `Create` | `button type="button"` | `button` (native) | its text |
| `Show Done List` | `div` | `role="checkbox"` | `aria-label` |
| `To do` | `ul` | `list` (native) | `aria-label` |
| `Done` | `ul` | `list` (native) | `aria-label` |
| a todo row | `li` | `listitem` (native) | `aria-label` (the title) |
| `Complete`, `Edit`, `Delete`, `Forget` | `button type="button"` | `button` (native) | their text |
| `Edit todo` | `input type="text"` | `textbox` (native) | `aria-label` |

Three conventions follow, and a scenario relies on all three:

- the *state* is stated, never implied: the checkbox carries its
  `aria-checked`, the buttons their `disabled` attribute, so an
  observer reads the state and not a colour;
- the interface is **stable**: a control with no meaning in the current
  state — nothing selected, nothing completed — stays in place and is
  disabled, so nothing appears, disappears or moves because a list is
  empty or an item is selected. Only the `Done` zone, unchecked by
  `Show Done List`, goes away — as a whole, with its title, its list,
  its frame and its `Forget` control;
- the selected todo is highlighted (bold title on a tinted row), the
  completed ones are struck through.

The page's controls carry their own action: each one sends a message to
the application over the page's websocket (gnoga's message format,
`<uid>|<action>|<argument>`), the argument being the todo index or the
text a commit applies, encoded by the page. The application then
renders the page again, from the new model, in one step.

## Layout

One window, three horizontal bands (`css/style.css`):

1. the **header**, at the top: the creation line — the `New task`
   textbox then the `Create` button — and the `Show Done List`
   checkbox;
2. the **body**: two zones side by side, framed and carrying their
   list's name as a title — `To do` on the left, with `Complete`,
   `Edit` and `Delete` under its list, `Done` on the right, with
   `Forget` under its list. Checked (the fresh state), the two zones
   share the width equally;
3. the **status bar**, the last row of the window, spanning its width,
   drawn sunken, carrying the `N items left` counter.

Unchecked, `Show Done List` takes the `Done` zone away as a whole and
the `To do` zone takes the whole width. Nothing else moves.

## Persistence

State file `todos.state` in the current directory, one line per
record:

- `S on` or `S off`: the `Show Done List` state;
- `U <title>`: a todo still to be done;
- `D <title>`: a completed todo.

The file is written on every model change (not on exit), so closing the
page never loses an acknowledged change, and a forgotten todo is gone
from the storage itself, not only from the display. An edition in
progress is not persisted: it does not even exist outside the page,
which holds the text until it commits it.
