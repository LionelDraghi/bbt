<!--
 bbt, the black box tester (https://github.com/LionelDraghi/bbt)
 SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
 SPDX-FileCopyrightText: 2026 Lionel Draghi
-->

# Mixer — GTK 4 implementation

Native GTK 4 application, observed and driven through the
accessibility (AT-SPI) backend: a window with the two channel regions
— each with its `Volume` slider and its `Level` spinbutton —, the
`Apply` control, and the `Confirm` dialog the press creates.

- builds a `./mixer` binary (`alr build`),
- satisfies the [behavior spec](../Mixer.md), with the widget naming
  contract the spec states,
- exposes the controls through their accessible names, set explicitly
  with `gtk_accessible_update_property` (GTK 4 does not propagate a
  widget's visible text as the accessible name of every control).

## Build and run

```
make pin          # first build of a fresh clone: the GtkAda pin
make build
./mixer
```

`make pin` is the documented first build (cf. the ToDoMVC witness): the
first `alr build` fails at the link, which is what materializes the
GtkAda pin under `alire/cache/pins`, then the pin library is built and
the final `alr build` links it. A machine that already ran it once only
needs `make build`.

## Scenarios

`make check` runs the behavior spec's scenarios — its
[Features](../Mixer.md#features) chapter: the suite is the
specification itself, one bbt document for the three backends — with
`--backend=gtk4` once the backend is in the `PATH`
(`make -C ../../../backends check-gtk4 APPLICATION=Mixer` does both).

The report lands next to the CLI suites' and ToDoMVC's, in
`docs/tests_results/<Platform>/<profile>/`, named after the
application and the backend:
`mixer_gtk4_gui_results.xml` and `.md`.

## What is implemented

Four increments: the window, the `Apply` control and the `Confirm`
dialog (increment 1), then the valued widgets of both channels
(increments 2 and 3) — the `Volume` slider of each channel
(increment 2) and its `Level` spinbutton (increment 3), the pointer
and typed projections of one model value — then the preset list
(increment 4).

The slider is a GtkScale over the channel level, its accessible name
`Volume`, its value the one the backend's AT-SPI `Value` interface
sets and reads, the value-changed emission updating the model and the
channel's readout (G085, cf.
[gui_features.md](../../../docs/gui_features.md#g085--slider-value-setting)).
The spinbutton is a GtkSpinButton over the same adjustment, named
`Level`, whose increment and decrement are the application's own
actions (`spin.increment`, `spin.decrement` on the channel's column —
the same carrier as a submit, G035) so that the backend's semantic
step presses the widget's arithmetic instead of setting a value
(G090, cf. [the proposal](../../../docs/proposed/G090_spinbutton.md)).

The preset list is a `GtkListBox` named `Presets`, its rows the spec's
`Flat`, `Vocal` and `Loud` options, and one click sets both levels at
once (through the adjustments the sliders and the spinbuttons share, so
every projection follows). Exactly one option is selected — the preset
the channels currently match, `Flat` on a fresh app, and none as soon
as a control moves them away from all three. A preset is a change like
any other: it opens no confirmation by itself, and reaches
`mixer.state` through `Apply`.

The model (two channels, a level from 0 to 10, a mute flag, an
exclusive solo option) is persisted to `mixer.state` when the
confirmation is accepted. The remaining controls — the mute toggle,
the solo group, the status line — arrive with the vocabulary that can
address them ([G045](../../../docs/proposed/G045_widget_states.md),
[G040](../../../docs/proposed/G040_alert_status.md)): the app carries
no control a scenario cannot reach.

Each channel is the spec's region: GTK 4 has no ARIA `region` widget,
and a plain box is a nameless `panel` on the bus, so the region is a
`GtkFrame` — the widget whose accessible role is GROUP, which AT-SPI
exposes as a `grouping` — its frame label centered and its accessible
name set to the channel name. A scenario thus asserts the composition
it drew: `there is a region named `Bass``, and
`the `Bass` region contains the `Volume` slider`.

Both channels carry the same accessible names: `Volume`, `Level` are
the contract's names, and the region is what says which one a step
means. A lookup by role and name alone resolves the first column in
tree order, the `Bass` one; the container step (`the `Treble` region
contains the `Volume` slider`) asserts the structure, and the scope
clause of any widget step (`the `Volume` slider in the `Treble` region
contains `8``) restricts the lookup — and a set, a press — to that
region's subtree, so a scenario reads and moves one channel at a time.

The [`web/`](../web/README.md) and [`adi2/`](../adi2/README.md)
projections are written. The second carries the same controls, through
a bridge that exposes neither a value nor an overlay: the dialog opens
and is driven by hand, but the role lookup does not see it, so its
scenario is what the [matrix](../../../docs/gui_matrix.md) records as
unreachable there (cf. [the proposal](../../../docs/proposed/mixer_witness_app.md)).

