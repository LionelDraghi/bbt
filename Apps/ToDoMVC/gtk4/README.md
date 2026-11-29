<!--
 bbt, the black box tester (https://github.com/LionelDraghi/bbt)
 SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
 SPDX-FileCopyrightText: 2026 Lionel Draghi
-->

# ToDoMVC — GTK 4 implementation

Native GTK 4 application, observed and driven through the AT-SPI
accessibility backend (the `bbt_gtk4` backend crate, launched with
`bbt --backend=gtk4`), on Linux.

- builds a `./todomvc` binary (`alr build`, with the GtkAda
  27 crate pinned in `alire.toml`),
- satisfies the [behavior spec](../ToDoMVC.md), symmetric to the
  [Adi2](../adi2/README.md) and [web](../web/README.md) witnesses: same
  model, same widget naming contract, same storage format,
- exposes the [widget naming contract](../ToDoMVC.md#widget-naming-contract)
  through the GTK accessibility layer: the visible text and the
  accessible name of every control are set explicitly (the entries via
  `gtk_accessible_update_property`, since GTK 4 does not propagate a
  name there).

## Build

The GtkAda crate is pinned to a commit of its GitHub sources — a
branch pin would follow AdaCore's `main`, whose project file can stop
parsing with the gprbuild the CI installs. Its library must be built
once, by GtkAda's own build system, before `alr build` can link it,
and Alire materializes the pin in a directory named after that commit
(`alire/cache/pins/gtkada4_<commit>`): the sequence is therefore a
target, which reads the commit from the manifest, rather than a
literal path:

```
make pin
```

It runs in the Alire environment (`alr exec`), because GtkAda's bare
`make` needs the compiler and `GPR_PROJECT_PATH` that Alire exports.
An `alr build` alone, on a fresh clone, fails at the link on purpose:
that first failure is what materializes the pin.

The project links the static `libgtkada.a` of the pin
(`with "gtkada.gpr"`, default `LIBRARY_TYPE=static`).

## Layout

One window, three horizontal bands, two zones side by side in the
middle one, exactly as the spec draws it:

```
+----------------------------------------------------------------+
| [ New task.................. ] [Create] [x] Show Done List     |  header
+-------------------------------+-------------------------------+
| To do                          | Done                          |
|   Buy milk                     |   Water the plants            |  body
|   Book the dentist             |                               |
| [Complete] [Edit] [Delete]     | [Forget]                      |
+-------------------------------+-------------------------------+
| 2 items left                                                    |  status bar
+----------------------------------------------------------------+
```

- the header holds the creation line — the `New task` field, then
  `Create` — and the `Show Done List` two-state control, checked on a
  fresh application;
- each zone is a `GtkFrame` carrying the list's own name as its title,
  with a border colour of its own (blue for `To do`, green for `Done`),
  and a minimal height, so that two empty zones still read as display
  zones;
- the controls that apply to a list sit under it: `Complete`, `Edit`,
  `Delete` under `To do`, `Forget` under `Done`;
- the status bar is the last row of the window and spans its width; it
  is drawn sunken (a darker panel, a darker top edge, a lit bottom one)
  and carries the `N items left` counter. It is always there, and the
  counter is always readable, so that no control appears, disappears or
  moves with the model;
- unchecking `Show Done List` takes the whole `Done` zone away — title,
  list, frame and `Forget` — and the `To do` zone then takes the whole
  width;
- a todo still to be done is blue, a completed one green and struck
  through, the selected one bold.

## AT-SPI roles and names

Every control is addressed by role + accessible name, never by
position; the application guarantees exactly this pair per control:

| Widget | AT-SPI role | Accessible name |
|---|---|---|
| Window | frame | `ToDoMVC` |
| New task field | text | `New task` (placeholder `What needs to be done?`) |
| Creation control | push button | `Create` |
| Done zone display | check box | `Show Done List`, with its checked state |
| To do list | list | `To do` |
| Done list | list | `Done` |
| One todo | list item | the todo title (both lists) |
| Item completion toggle | push button | `Complete` |
| Item editing trigger | push button | `Edit` |
| Item deletion control | push button | `Delete` |
| Item editing field | text | `Edit todo` |
| Done purge | push button | `Forget` |
| Counter | label | `N items left` / `1 item left` |

The rows are `GtkListBoxRow`s of a `GtkListBox` per zone: a row is the
semantic list item, named with the todo title, and the target of the
`select` step. An empty list has no row at all, which is what the
`is empty` and `has N items` steps read. `Complete`, `Edit` and
`Delete` are single controls applying to the selection: `Edit todo`
exists only while an edition is open, and the three of them plus
`Forget` are insensitive when they have nothing to apply to.

## Notes for the AT-SPI backend users

- GTK 4 reports a `GtkListBox` under the AT-SPI *list* role (31), never
  under *list box* (98), which no GTK widget emits: the backend resolves
  both the `list` and the `listbox` words on the same role pair, the
  choice list being told from a plain list by its rows' selected state,
  not by a distinct role;
- a `GtkCheckButton` carries its role, its name and its checked state
  (`gtk_accessible_update_state`, GTK_ACCESSIBLE_STATE_CHECKED) but no
  AT-SPI action at all: the control exposes a `toggle` action of its
  own, through an inserted action group, and that is what the press
  step activates. The rows are made pressable the same way, with a
  `select` action each;
- a GTK 4 app connects to the accessibility bus only when the session
  reports `org.a11y.Status.IsEnabled = true` — on a test desktop,
  enable it first (`dbus-send ... org.freedesktop.DBus.Properties.Set
  org.a11y.Status IsEnabled variant:boolean:true`), then launch the
  app;
- a fresh GTK 4 application registration on the AT-SPI registry can
  take a few seconds: the backend's bounded-window polls (6 s deadline)
  need headroom on loaded sessions;
- GTK 4 has no `gtk_main` and a plain GTK 4 application need not be a
  `GtkApplication`: the event loop is the default main context's
  (`Main_Context_Iteration`), and it must not be paced by a sleep —
  toolkit, accessibility bus and the deferred text changes of the
  AT-SPI bridge then queue up, and a control press reads a field whose
  value the previous step typed but that the loop has not dispatched
  yet;
- an edition is committed by validating the edit field and by leaving
  it; the vocabulary has no key events, so selecting another todo
  commits the open edition explicitly, and pressing `Edit` again
  cancels it (the previous title is restored untouched).

## Persistence

State file `todos.state` in the current directory, in the format the
Adi2 and web witnesses share: one `U <title>` (undone) or `D <title>`
(done) line per todo, plus one `S on` / `S off` line for the state of
the `Show Done List` control. The file is written on every model change
(not on exit), so closing the window never loses an acknowledged
change, and it exists even with no todo — a restart with the Done zone
collapsed starts collapsed. An edition in progress is never persisted:
restarting discards it. `Forget` removes the purged todos from the
file, so a purged todo never comes back.
