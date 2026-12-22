# GUI capability matrix <!-- omit from toc -->

What bbt can do on a GUI today, on which platform, through which
toolkit: one row per vocabulary entry, one column per backend and
platform, one comment column for what the cell cannot say.

This page does not specify the vocabulary — every row links to its
feature page in [gui_features.md](gui_features.md) — nor the crates,
which are in [backends.md](backends.md). It deliberately carries no
test column: the scenarios that exercise a feature are listed under
`Verified by` on its feature page, and the feature × test coverage is
a separate matrix. Here, a cell is about the implementation.

## The cells

A cell is one token, optionally followed by ` — ` and a short note;
the note qualifies the state, it never changes it.

| Token   | Meaning |
|---------|---------|
| `yes`   | implemented by that backend on that platform |
| `?`     | implemented, platform unproven: the backend declares the platform, but no run there is recorded |
| `no`    | not implemented by that backend: the step still parses, and fails at execution with a diagnostic |
| `n/a`   | out of reach of the platform or of the toolkit |

Markdown tables carry no checkbox (GFM renders `- [x]` in list items
only), so the state is a word. A `?` is about the platform, not about
the entry: it becomes `yes` when a run on that platform is recorded,
never because the code looks right. `yes`, in turn, is a statement
about the code — whether a scenario exercises the entry is the coverage
matrix's business, not this page's.

## Backends, platforms, toolkits

The GUI surface is what the backend reads and drives; the transport is
how it reaches it. The columns of the matrix below are the pairs a
backend declares (`[available]` in its manifest): a backend that
cannot run on a platform has no column there, so no cell ever means
"this backend does not exist here".

| Backend  | GUI surface | Transport | Declared platforms | Prerequisites |
|----------|-------------|-----------|--------------------|---------------|
| `gtk4`   | GTK 4 widgets, as exposed by the toolkit | AT-SPI (`libatspi`), through the session accessibility bus | Linux (X11, Wayland) | `--backend=gtk4`; a running accessibility bus (`at-spi2-core`); a display — the CI uses Xvfb |
| `webapp` | a web page, not a widget tree: role, accessible name and content are computed on the DOM by injected scripts | W3C WebDriver: `chromedriver` steers a chromium/chrome | Linux, Windows, macOS (no `[available]` restriction) | `--backend=webapp`; `chromedriver` and a chromium/chrome binary in the `PATH`; the witness serves its page, the backend navigates to `BBT_WEBAPP_URL` |
| `adi2`   | an Adi2 application (Ada 2022, SDL3), read through the toolkit's own development bridge: the widget tree, with each node's geometry, states and flags | `Adi.MCP`: a file IPC session, one directory per launched process, a sentinel saying it is up; no driver, no bus | Linux | `--backend=adi2`; a display; the witness built in the development profile, where the bridge is compiled — any other profile builds a plain application, which the backend reports as such |

### Keyboard injection on gtk4

Measured on at-spi2-core 2.62.2 (2026-12-20): `atspi_generate_keyboard_event`
is accepted by the registryd but delivers no key on a native Wayland
session (22 accepted calls in a recorded run, no key received by the
application, against a positive control proving the observation), while
the same call delivers keys under X11. The keyboard steps — `I press the
key <key>`, the key combinations, and the `Return` synthesis of `I enter`
when the field exposes no submit action — are therefore exercised under
X11 (the headless run of `Apps/Editor/gtk4/run-headless.sh`, Xvfb with a
window manager holding the X focus) and are not runnable on a native
Wayland session with the standard AT-SPI daemon. The other steps, which
go through semantic AT-SPI interfaces (`DoAction`, `EditableText`,
`Value`), run on both. `Apps/Editor/gtk4/run-headless.sh` encapsulates
the environment the headless run needs on a Wayland session: `GDK_BACKEND=x11`,
a private session bus with the registryd launched manually (the
`SystemdService=` of `org.a11y.Bus.service` would otherwise delegate
activation to the graphical session), and a window manager for the X
focus.

The witness applications (GTK 4, web and Adi2) satisfy
the same [widget naming contract](../Apps/ToDoMVC/ToDoMVC.md#widget-naming-contract):
the scenarios target roles and accessible names only, never positions
or pixels.

## Vocabulary matrix

Rows follow the feature numbering of
[gui_features.md](gui_features.md); the id links to the feature, which
states the semantics, the grounding and the open questions.

| Entry (feature) | gtk4 Linux | webapp Linux | webapp Windows | webapp macOS | adi2 Linux | Comment |
|-----------------|------------|--------------|----------------|--------------| --- |---------|
| [G005](gui_features.md#g005--launch-and-window-observation) `When I run <cmd>` | yes | yes | yes | ? | yes | launch, not a step on its own: any previous instance is closed first; gtk4 waits for the frame, webapp waits for the server url, then navigates |
| [G005](gui_features.md#g005--launch-and-window-observation) `a window appears` | yes | yes | yes | ? | yes | the "window" is mapped per backend: the GTK frame, the page and its document |
| [G005](gui_features.md#g005--launch-and-window-observation) `a window named <title> appears`, `there is a window named <title>` | yes | yes | yes | ? | yes | both forms are exercised by the witness stories; the witness apps expose a single window, so the "several windows" diagnostic is not exercised |
| [G010](gui_features.md#g010--text-content-of-a-window) `the window contains <text>` | yes | yes | yes | ? | yes | gtk4 reads the accessible names and `Text` interface content of the application subtree, dialogs included; webapp reads the rendered text of the page, and reads until two reads agree, since the application refreshes asynchronously |
| [G015](gui_features.md#g015--button-by-accessible-name-with-enabled-state) `there is a <role> named <name>` | yes | yes | yes | ? | yes | the role coverage itself differs, cf. [roles](#roles); a hidden widget is not found |
| [G015](gui_features.md#g015--button-by-accessible-name-with-enabled-state) `the <name> region contains the <name> <role>`, `does not contain` | yes | yes | ? | ? | yes | the container-scoped lookup: the contained widget is searched in the container's subtree only, which is what tells two regions' same-named controls apart (the Mixer channels both carry `Volume` and `Level`); gtk4 searches the AT-SPI subtree of the container node, webapp the DOM subtree of the element, adi2 the nodes whose path the container's path prefixes; the negated form is the step polarity, cf. [D13](dev/design_discussions.md#d13-negation-as-a-step-polarity) |
| [G015](gui_features.md#g015--button-by-accessible-name-with-enabled-state) `the <name> <role> is enabled / disabled` | yes | yes | yes | ? | yes | the user-visible state is asserted, never a toolkit attribute: the scenario never sees `aria-disabled`; GTK 4 never reports the AT-SPI `enabled` state, the backend reads `sensitive` |
| [G015](gui_features.md#g015--button-by-accessible-name-with-enabled-state) `the <name> <role> is selected`, `is not selected` | yes | yes | yes | ? | yes | the selected state of a choice list item (G045): GTK 4 reads the AT-SPI `selected` state, webapp the `aria-selected` attribute, adi2 the toolkit's serialized `selected` flag; on GTK 4 the app sets the state itself, since a `GtkListBox` row's selection is the app's business |
| [G015](gui_features.md#g015--button-by-accessible-name-with-enabled-state) `the <name> checkbox is checked`, `is not checked` | yes | yes | yes | ? | yes | the checked state of a two-state control (G045): GTK 4 reads the AT-SPI `checked` state, webapp the `aria-checked` attribute, adi2 the toggled state of the toolkit's switch, serialized as its selected state — the widget the `checkbox` role resolves to, Adi2 carrying no check box of its own |
| [G015](gui_features.md#g015--button-by-accessible-name-with-enabled-state) `… in the <name> region`, on any widget step | yes | yes | ? | ? | ? | the scope clause: the lookup of the step is restricted to the container's subtree, and a container that is not found matches nothing — gtk4 searches the AT-SPI subtree of the container node, webapp the DOM subtree of the element; adi2 restricts the bridge's tree by path prefix, implemented and not exercised by its witness yet (cf. its README) |
| [G020](gui_features.md#g020--press-action-on-a-control) `I press the <name> <role>` | yes | yes | yes | ? | yes | a semantic action, not injected input: the AT-SPI `DoAction` interface on GTK 4, a click on the element on the web; the canonical verb for a button, and the synonym of `select` for an item |
| [G020](gui_features.md#g020--press-action-on-a-control) `I select the <name> listitem` | yes | yes | yes | ? | yes | the natural wording for an item — `selected` is what the user sees, the row changing colour — with the same action and the same rule as `press`; every story uses it but one, which keeps a `press` on an item to exercise the synonym |
| [G035](gui_features.md#g035--type-text-into-a-field-and-enter-it) `I type <text> into the <name> textbox` | yes | yes | yes | ? | yes | sets the accessible value with no validation side effect; webapp writes it again when the application cleared it |
| [G035](gui_features.md#g035--type-text-into-a-field-and-enter-it) `I enter <text> into the <name> textbox` | yes | yes | yes | ? | yes | the commit is a `Return` keyboard synthesis — the AT-SPI `activate` action is a silent no-op on GTK 4 — so a system-input tier action, cf. [S001](specifications.md#s001--action-provenance) |
| [G080](gui_features.md#g080--list-structure-with-content-and-emptiness-checks) `there is a <name> list` | yes | yes | yes | ? | yes | the role-word form of `there is a <role> named <name>`: same lookup |
| [G080](gui_features.md#g080--list-structure-with-content-and-emptiness-checks) `the <name> <role> is empty` | yes | yes | yes | ? | yes | the emptiness is the role's, per family (decided, cf. [G080](gui_features.md#g080--list-structure-with-content-and-emptiness-checks)): no text for a `textbox` (its value read), no item for a `list`, a diagnostic for a role the qualifier means nothing about; exercised by the two witness lists and the Editor's field |
| [G080](gui_features.md#g080--list-structure-with-content-and-emptiness-checks) `the <name> <role> contains <text>`, `does not contain <text>` | yes | yes | yes | ? | yes | rendered text of the subtree, and the current value of a valued widget (G085); the negated form is the step polarity, cf. [D13](dev/design_discussions.md#d13-negation-as-a-step-polarity) |
| [G080](gui_features.md#g080--list-structure-with-content-and-emptiness-checks) `the <name> <role> has <n> items` | yes | yes | yes | ? | yes | the child count of the accessor: ARIA has no list size, its `aria-setsize` is carried per item |
| [G085](gui_features.md#g085--slider-value-setting) `I set the <name> <role> to <value>` | yes | ? | ? | ? | no | the semantic value set of a valued widget: the AT-SPI `Value` interface set on GTK 4, read back through the same interface by the `contains` content check; the Mixer witness carries the only slider, on its `Bass` channel, so the web columns wait for a web projection to be exercised, and the Adi2 bridge serializes no value — a set there is not representable (cf. [the proposal](proposed/mixer_witness_app.md)) |
| [G095](gui_features.md#g095--window-close-and-cross-scenario-application-lifetime) `I close the window`, `I close the <title> window` | yes | yes | yes | ? | yes | graceful close through the application's own path; gtk4 uses the AT-SPI `window.close` action by name, then a reported process-level fallback; webapp closes the page, the server outliving it by design; both forms are exercised; the Mixer witness opens a dialog, so the plain form now meets a second window — it counts the windows still showing, and the ambiguity diagnostic itself is not tested |

A form enters this table in the same commit as the grammar rule and the
backend that implements it. The forms the grammar does not carry yet
have no row here: [specifications.md](specifications.md#2-proposed-features)
lists them with their milestone, and each one gets its row when it is
absorbed.

## Roles

The role words a scenario may name, and how each backend answers them
— the second axis of the same capability question, since a backend
that implements a step against a role it cannot resolve supports
nothing.

| Role word | gtk4 Linux | webapp Linux | webapp Windows | webapp macOS | adi2 Linux | Comment |
|-----------|------------|--------------|----------------|--------------| --- |---------|
| `button` | yes | yes | yes | ? | yes | |
| `textbox` | yes | yes | yes | ? | yes | |
| `list` | yes | yes | yes | ? | yes | |
| `listitem` | yes | yes | yes | ? | yes | |
| `listbox` | yes | yes | yes | ? | yes | the choice list of G050: GTK 4 reports a `GtkListBox` under the *list* role, so the backend resolves `list` and `listbox` on the same role pair; adi2 matches the same `list_box` widget family |
| `option` | yes | yes | yes | ? | yes | the item of the choice list, the role the selected state is read on; on GTK 4 it is the row role (list item, 32), on adi2 a row label inside a list box |
| `checkbox` | yes | yes | yes | ? | yes | AT-SPI `CHECK_BOX` (7) on GTK 4, the `role="checkbox"` attribute or the native `input[type=checkbox]` on the web, the toolkit's switch family on adi2 — Adi2 has no distinct check box, its switch is the two-state control |
| `slider` | yes | yes | yes | ? | yes — named by the preceding label, no value serialized | AT-SPI `SLIDER` (51) on GTK 4, the widget the `Value` interface is read and set on (G085); the Mixer witness carries the two of them, one per channel. Adi2's slider widget carries no text, so the backend names it by the label that precedes it in tree order; the bridge serializes no value, so a set there stays out of reach |
| `region` | yes | yes | yes | ? | yes | the named section a designer groups controls in: ARIA `region` on the web (the witness writes `role="region"` with an `aria-label`), AT-SPI `GROUPING` (99) on GTK 4 — GTK has no ARIA REGION widget, and a plain box is a nameless `PANEL`, so the region is a `GtkFrame`, the widget whose role is GROUP; on adi2 the widget kind is a box, its accessible name the `Set_Label` the bridge reports apart from the widget's own text (adi2 #22) |
| `dialog` | yes | yes | yes | ? | yes — an Adi2 dialog is an overlay, and the backend reads the overlay trees the bridge serializes apart from the root tree, as it reads the root; the word resolves on the dialog widget kind, the name on the title the dialog paints | the generic `there is a <role> named <name>` form resolves the word, but the dedicated step waits for G025 ([proposed](proposed/G025_dialog_eventually.md)); the Mixer witness opens one (its `Apply` story): the positive step passes on the three backends, the dismissal assertion still races on adi2, whose click lands one frame after the command's answer |
| any other ARIA role | no — unknown roles never match | yes — the DOM mapping | yes — the DOM mapping | ? | yes — a role word is matched against the widget kind, by substring, so any word resolves and the wrong one finds nothing | gtk4 maps a closed set on the AT-SPI role ids (`button`, `textbox`, `dialog`, `list`, `listbox`, `listitem`, `option`, `checkbox`, `slider`, `region`); webapp reads the explicit `role` attribute, else maps the native element, coarsely (`input` answers `textbox`, whatever its `type`) |

## Recorded runs

Each check writes its JUnit report and its Markdown index in the selected
results directory: `tests/results/` for local runs, or
`docs/tests_results/<platform>/<profile>/` when CI overrides `RESULTS_DIR`.
Reports are named after the backend (`<backend>_gui_results.xml` and
`<backend>_gui_results.md`) by the witness Makefile of the backend
(`make check` in `Apps/ToDoMVC/<kind>`, reached through
`make -C backends check-<kind>`). Local reports are ephemeral development
aids. CI keeps one flat directory per platform and profile, and publishes
the records with `git add -f`, so that a column of this page can be diffed
against the last recorded run of the same platform.

| Column | Evidence |
|--------|----------|
| gtk4 Linux | [backend-gtk4.yml](../.github/workflows/backend-gtk4.yml) runs the suite headless (Xvfb, `at-spi2-core`) on every push, through `make check` and the `--backend=gtk4` launcher, and publishes the result as `docs/tests_results/Linux/validation/gtk4_gui_results.xml` |
| adi2 Linux | no run recorded: the 0.7.0-dev changelog states the suite passes against the Adi2 witness, and `make -C backends check-adi2` reproduces it with a display and a development-profile build — no CI job runs it yet |
| webapp Linux | no run recorded: the 0.7.0-dev changelog states the suite passes against the web witness, and `make -C backends check-webapp` reproduces it with a driver and a browser in the `PATH` — no CI job runs it yet |
| webapp Windows | `docs/tests_results/Windows/validation/webapp_gui_results.xml`: 7 scenarios, every step passes, `chromedriver` 157.0.8103.78 steering Chrome 157.0.8103.79 headless, last run 2026-11-27; no CI job runs this suite, so the record is committed by hand. It is not yet stable: two runs out of about twelve failed on a single `cannot press listitem`, on different steps and with either wording (`I press` or `I select`), a fresh app as well as a row just moved to `Done`, while the same stories run alone never failed (7 runs) — the lookup is polled, so the click itself is the suspected point, and no fix is in |
| webapp macOS | nothing recorded |

## Keeping it true

- A cell changes state in the commit that changes the code or records
  the run. A `?` becomes `yes` on a recorded run of the shared suite on
  that platform, not on a reading of the code.
- The columns are the declared `(backend, platform)` pairs: adding a
  backend or a platform adds a column, and a backend that does not
  exist yet has none, so that no cell is a blanket "not applicable".
- The page is hand-maintained today, and that is its weakness: the
  runs are recorded per platform and per backend, and the page does not
  read them. The intended source of truth is the backend's own
  capability declaration — the capability report of
  [S001](specifications.md#s001--action-provenance) and G050 — with the
  columns generated from those declarations and from the recorded runs.
  A declaration contradicting a run then breaks CI instead of drifting
  the doc.
- Until then, review reads a diff of this table the way it reads a diff
  of the code: a `yes` without a run behind it is the thing to
  challenge.
