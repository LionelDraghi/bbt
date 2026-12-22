<!--
 bbt, the black box tester (https://github.com/LionelDraghi/bbt)
 SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
 SPDX-FileCopyrightText: 2026 Lionel Draghi
-->

# Editor — GTK 4 implementation

Native GTK 4 application, observed and driven through the AT-SPI
accessibility backend (the `bbt_gtk4` backend crate, launched with
`bbt --backend=gtk4`), on Linux.

- builds a `./editor` binary (`alr build`, with the GtkAda 27 crate
  pinned in `alire.toml`),
- satisfies the [behavior spec](../Editor.md), symmetric to the
  [web](../web/README.md) witness: same model, same widget naming
  contract,
- exposes the [widget naming contract](../Editor.md#widget-naming-contract)
  through the GTK accessibility layer: the accessible name of every
  control is set explicitly (`gtk_accessible_update_property`), since
  GTK 4 does not reliably propagate one from the visible text.

## What this projection pins

The Editor document is where the GUI vocabulary meets menus, keyboard
focus navigation and accelerators; this projection is the one that
shows what the toolkit does on its own, and what the application has
to add:

- the menu bar, the F10 / arrow / Escape navigation and the focus
  return to the text field come from `GtkPopoverMenuBar`;
- the accelerators (`Ctrl+N`, `Ctrl+O`, `Ctrl+S`, `Ctrl+G`, `F1`) are
  carried by a `Gtk.ShortcutController` attached to the *window*, not
  by application accelerators: an application accelerator keeps firing
  while a dialog has the focus, which the document forbids;
- the status bar is a box holding the status text, named through its
  accessible name: GTK 4 has no status bar widget, and no way to give
  a widget a role of its own (the `gtk4` backend maps the `status`
  vocabulary word to the AT-SPI role that box carries).

## Build

The GtkAda crate is pinned to a commit of its GitHub sources — a
branch pin would follow AdaCore's `main`, whose project file can stop
parsing with the gprbuild the CI installs. Its library must be built
once, by GtkAda's own build system, before `alr build` can link it,
and Alire materializes the pin in a directory named after that
commit: `make pin` does both steps, in that order (the first `alr
build` is expected to fail at the link, that is what materializes the
pin).

```sh
make pin     # first build of a fresh clone
make build   # afterwards
```

## Run the scenarios

```sh
make check
```

The run goes through the bbt launcher (`--backend=gtk4`), records its
results in `tests/results/` locally (or in
`docs/tests_results/<platform>/<profile>/` when CI overrides `RESULTS_DIR`)
as `editor_gtk4_gui_results.*`, and prints the exact command line. It
needs a display with the accessibility bus, and it injects real key events:
a headless CI runs
it under `xvfb-run` inside a `dbus-run-session`, on an idle desktop
for the interactive case.
