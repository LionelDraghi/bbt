<!--
 bbt, the black box tester (https://github.com/LionelDraghi/bbt)
 SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
 SPDX-FileCopyrightText: 2026 Lionel Draghi
-->

# Mixer — GTK 4 implementation

Native GTK 4 application, observed and driven through the
accessibility (AT-SPI) backend: a window with the `Apply` control, and
the `Confirm` dialog the press creates.

- builds a `./mixer` binary (`alr build`),
- satisfies the [behavior spec](../Mixer.md) and its
  [witness stories](../docs/features), with the widget naming contract
  the spec states,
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

`scenarios/` links the shared witness stories (`../docs/features`) —
one suite per backend, the same expectations: `make check` runs them
with `--backend=gtk4` once the backend is in the `PATH`
(`make -C ../../../backends check-gtk4 APP=Mixer` does both).
`make check STORY=apply_and_confirm.md` restricts the run to one story.

The report lands next to the CLI suites' and ToDoMVC's, in
`docs/tests_results/<Platform>/<profile>/`, named after the
application and the backend:
`mixer_gtk4_gui_results.xml` and `.md`.

## What is implemented

Two increments: the window, the `Apply` control and the `Confirm`
dialog (increment 1), and the `Volume` slider of the `Bass` channel
(increment 2) — a GtkScale over the channel level, its accessible
name `Volume`, its value the one the backend's AT-SPI `Value`
interface sets and reads, the value-changed emission updating the
model and the channel label (G085, cf.
[gui_features.md](../../../docs/gui_features.md#g085--slider-value-setting)).
The model (two channels, a level from 0 to 10, a mute flag, an
exclusive solo option) is persisted to `mixer.state` when the
confirmation is accepted. The remaining controls — the spinbutton,
the mute toggle, the solo group, the status line — arrive with the
vocabulary that can address them
([G090](../../../docs/proposed/G090_spinbutton.md),
[G045](../../../docs/proposed/G045_widget_states.md),
[G040](../../../docs/proposed/G040_alert_status.md)). Until then the
Treble channel is a plain label, visual only, and its level is the
default: the app carries no control a scenario cannot reach.

The `web/` and `adi2/` projections are not written yet; the adi2 one
depends on a decision about the bridge, which serializes neither a
value nor a checked state (cf.
[the proposal](../../../docs/proposed/mixer_witness_app.md)).
