<!--
 bbt, the black box tester (https://github.com/LionelDraghi/bbt)
 SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
 SPDX-FileCopyrightText: 2026 Lionel Draghi
-->

# Mixer — Adi2 implementation

Desktop application built on [Adi2](https://github.com/ovenpasta/adi2)
(Ada 2022, SDL3), driven through the adi2 backend: the application is
instrumented with Adi2's own development bridge (`Adi.MCP`), and
observations and interactions travel over that bridge's file IPC
session, namespaced by the launched pid, instead of the accessibility
bus or a browser.

- builds a `./mixer` binary (`alr build`),
- carries the same model, the same
  [widget naming contract](../Mixer.md#widget-naming-contract) and the
  same storage format as the [GTK 4](../gtk4/README.md) and
  [web](../web/README.md) implementations,
- exposes the contract through the probe interface, in the conventions
  the bridge allows (below).

## Build and run

```
alr build
./mixer
```

Adi2 is pinned in `alire.toml` (commit, not yet in the community
index); its SDL3 dependencies resolve to the system libraries through
Alire's external definitions (`libsdl3`, `libsdl3_ttf`,
`libsdl3_image`), so a system with the SDL3 development packages builds
it with no further setup. The application needs a display.

The build profile is the probe switch: `[build-profiles] adi2 =
"development"` compiles the bridge (Adi2's `src/mcp`), any other profile
compiles its documented no-op stub, and the binary is then a plain
application that the adi2 backend cannot drive — it fails with a
message saying so, never silently un-probed.

## Scenarios

The suite is the specification itself: the Features chapter of
`../Mixer.md` holds the scenarios, one document for the three backends.
`make check` runs it with `--backend=adi2` once the backend is in the
`PATH` (`make -C ../../../backends check-adi2 APPLICATION=Mixer` does
both), and records the run in `tests/results/` locally (or in
`docs/tests_results/<Platform>/<profile>/` for CI) as
`mixer_adi2_gui_results.*`.

## What is implemented

The window, its two channel regions — each with its `Volume` slider
over the level readout, its `Level` input and its `Mute` toggle — the
`Apply` control, the `Confirm` dialog the press opens, and the status
line. Both projections of a level show the one model value: dragging or
stepping the slider updates the input and the readout, and the input's
own steps do the same in return. The mute toggle is the toolkit's
switch, its `checked` state the muted one, persisted as the `M <channel>`
state line.

Nothing reaches `mixer.state` before the confirmation is accepted: an
`OK` writes the model and announces `Levels applied`, a `Cancel` or a
dismissal writes nothing, and a change left unconfirmed is lost.

## Naming and interaction, as the bridge allows

The bridge serializes a widget's own text and its `Set_Label` overlay
apart (Adi2 #22), so:

- **names**: the window title is the root widget's own label, declared
  for the bridge and painted transparent (the window decoration already
  shows it); each region is a box whose label is the channel name, which
  is how `there is a region named `Bass`` resolves — declared, not
  painted: the label channel is drawn, and the visible title is the
  label widget the region holds, so painting both would show the name
  twice; the slider and the value input carry no text of their own (the
  input reports its value) and are named by the label that immediately
  precedes them in tree order — `Volume` and `Level`, the backend's
  counterpart of a mnemonic widget; the mute switch is named by its own
  label, the way Adi2 #22 prescribes;
- **roles**: the widget kind, by family — the slider is an
  `Integer_Slider` (`slider_widget`, hence the `slider` role), the
  level input an `Integer_Value_Input`, the dialog a `dialog_widget`,
  the mute toggle a `switch` (`toggle button`);
- **value**: the level shows beside the slider (and in the input), so
  the slider's graduations need no label of their own; an arrow key on
  the focused slider moves the level by one step.

## What the bridge does not expose

Three gaps of the transport, all of them documented in
[the matrix](../../../docs/gui_matrix.md), none of them a property of
the application:

- the bridge serializes no **value**: the spec's `I set the Volume
  slider to <n>` (G085) and `I increment the Level spinbutton` (G090)
  steps are not representable on adi2 — the level is reachable by
  keyboard and pointer, not by a semantic set;
- the dialog is an **overlay**, and the `widget_tree` answer lists the
  overlays outside the tree the backend parses: the press opens the
  dialog and a hand at the keyboard drives it, but `there is a dialog
  named Confirm` finds nothing.

## Persistence

State file `mixer.state` in the current directory, in the format the
other implementations read: one `C <channel> <level>` line per channel
and a `S <option>` line for the solo state (`none` for the released
one). Written when the confirmation is accepted, never on exit: a
restart shows the last accepted model.
