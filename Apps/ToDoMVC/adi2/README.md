<!--
 bbt, the black box tester (https://github.com/LionelDraghi/bbt)
 SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
 SPDX-FileCopyrightText: 2026 Lionel Draghi
-->

# ToDoMVC — Adi2 implementation

Desktop application built on [Adi2](https://github.com/ovenpasta/adi2)
(Ada 2022, SDL3), driven through the adi2 backend: the application is
instrumented with Adi2's own development bridge (`Adi.MCP`), and
observations and interactions travel over that bridge's file IPC
session, namespaced by the launched pid, instead of the accessibility
bus.

- builds a `./todomvc` binary (`alr build`),
- satisfies the [behavior spec](../ToDoMVC.md) and its
  [witness stories](../ToDoMVC.md#features), with the same model, the same
  widget naming contract and the same storage format as the
  [GTK 4 implementation](../gtk4/README.md),
- exposes the [widget naming
  contract](../ToDoMVC.md#widget-naming-contract) through the probe
  interface, in the conventions the bridge allows (below).

## Build and run

```
alr build
./todomvc
```

Adi2 is pinned in `alire.toml` (commit, not yet in the community
index); its SDL3 dependencies resolve to the system libraries through
Alire's external definitions (`libsdl3`, `libsdl3_ttf`,
`libsdl3_image`), so a system with the SDL3 development packages builds
it with no further setup. The application needs a display.

The build profile is the probe switch: `[build-profiles] adi2 =
"development"` compiles the bridge (Adi2's `src/mcp`), any other
profile compiles its documented no-op stub, and the binary is then a
plain application that the adi2 backend cannot drive — it fails with a
message saying so, never silently un-probed.

## Scenarios

The suite is the specification itself: the Features chapter of
`../ToDoMVC.md` holds the scenarios, one document for the three
backends. `make check` runs it with `--backend=adi2` once the backend
is in the `PATH` (`make -C ../../../backends check-adi2` does both).

## Notes for the adi2 backend users

The bridge serializes one text per widget and no accessible name, so
the mapping conventions are (the backend documents them, and the probe
audit grounds them):

- **names**: a text bearing widget is named by its text — a button is
  what it displays — and a widget carrying none is named by the label
  that immediately precedes it in tree order: the `New task` label and
  its field, the `To do` title and its list; the window title is the
  root widget's own label, declared for the bridge and left unpainted
  since the window decoration already shows it;
- **roles**: the widget kind, by family — a text input is a `textbox`,
  a list box a `list` (the choice list `listbox` too, the widget being
  the same), and its rows (plain label widgets) the `listitem`s (the
  choice list `option` too);
- **states**: the serialized `disabled` state drives the enabled
  checks, the serialized `selected` state the selection; the `Show Done
  List` control is the toolkit's switch, the widget the `checkbox` role
  resolves to — Adi2 carries no check box of its own — and its toggled
  state is what the `checked` check reads;
- a switch is named by its own label: it derives from a label widget,
  and a label widget is named by its text, not by the widget label a
  box carries. The visible name is an ordinary label before it in the
  row, exactly like the fields and the two lists.

Deviations from the reference projection, and why:

- an `enter` step needs a field that sees its Return key: Adi2's text
  input handles none, so the field type derives from it and reports
  Return (`src/todomvc_fields.ads`); a field built through the
  extension store is also born with neither the `Clickable` nor the
  `Focusable` flag, so the field package raises both — without them
  the widget takes no click and no key;
- the two lists are titled by a label widget above them rather than by
  their own label: a container paints that one inside its clipped
  content box, where the frame cuts it and it covers the first row;
- the switch's own text is declared for the bridge and painted
  transparent: the name is visible as the label beside it, and drawing
  it again inside the 44 px track would only smear the knob.

## Layout

The three bands of the specification, and the one deviation the
toolkit forces:

- the header carries the creation line and the `Show Done List` switch;
- the body carries the two zones side by side, each equal half of the
  width (`flex-basis: 0` plus `flex-grow: 1`), each holding its list
  and, under it, the controls that apply to it — `Complete`, `Edit`
  and `Delete` under `To do`, `Forget` under `Done`;
- the status bar is the last row of the window, spanning its width and
  flush with the bottom edge: the root box carries no padding of its
  own — the bands do — so nothing insets it. It is drawn sunken, a
  darker panel under a darker top edge and a lit bottom one, so that
  the band reads even when its counter has nothing to announce.

## Persistence

State file `todos.state` in the current directory: a `S on` /
`S off` line for the `Show Done List` state, then one `U <title>`
(undone) or `D <title>` (done) line per todo, in creation order.
Written on every model change (not on exit), so closing the window
never loses an acknowledged change. An edition in progress is not
persisted, and `Forget` deletes the purged todos from the file too.
