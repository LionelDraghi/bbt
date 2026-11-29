# Mixer — a valued-widget witness app <!-- omit from toc -->

Source: discussion with the project owner (2026), on the second
witness application that G085 and G090 declare as their precondition
Milestone: 2 — wider ARIA vocabulary (Web)
Status: increments 1 and 2 are absorbed — G085 is in
[gui_features.md](../gui_features.md), the gtk4 witness exposes the
`Volume` slider, its story is
[volume_slider.md](../Apps/Mixer/docs/features/volume_slider.md);
the spinbutton, the mute toggle, the solo group and the status line
wait for their proposals (G090, G040), and the web and adi2
projections for the adi2 bridge decision

## Need

[ToDoMVC](../../Apps/ToDoMVC/ToDoMVC.md) exercises structure: lists,
items, text, buttons, one window. It cannot host a slider
([G085](G085_slider.md) states it: "the ToDoMVC app holds no slider"),
a spinbutton ([G090](G090_spinbutton.md), same precondition), a dialog
appearing after an action ([G025](G025_dialog_eventually.md)), a
status announcement ([G040](G040_alert_status.md)), a state beyond
enabled ([G045](G045_widget_states.md)) or a focus movement
([G060](G060_focus_navigation.md)). A second witness app is the
missing precondition for most of milestone 2.

It has to stay small: a witness app is written once per backend, so
every screen is three implementations, one shared suite and one
capability-matrix column.

## Intended outcome

`Apps/Mixer/` — one window, two channels, one persisted model — on the
ToDoMVC pattern:

- `Apps/Mixer/Mixer.md`: the behaviour specification, with the widget
  naming contract below and the requirements in prose;
- `Apps/Mixer/docs/features/`: the shared witness stories, executable
  bbt scenarios, linked from each implementation's `scenarios/`;
- `Apps/Mixer/gtk4/`, `Apps/Mixer/web/`, `Apps/Mixer/adi2/`: one
  implementation per backend, each building a `mixer` binary, each
  satisfying the same specification.

## The application

Two channels, `Bass` and `Treble`. A channel carries a level, a mute
flag and the solo selection; the model is persisted in `mixer.state`,
one line per fact — `C <channel> <level>` (level 0 to 10), `M
<channel>` (muted), `S <channel>|none` (solo) — written when the
confirmation is accepted, never on exit, so that an unconfirmed change
is lost and a scenario can assert it.

## Widget naming contract

Role + accessible name only, never positions or pixels. The gate
column says which capability a row depends on: a row whose gate is
not absorbed yet is the specification's future, not a writable
scenario.

| Widget | Role | Accessible name | Gate |
|---|---|---|---|
| Window | window | `Mixer` | G005, absorbed |
| Apply control | button | `Apply` | G015, absorbed |
| Level field | spinbutton | `Level` | G050 (role), G090 (value, increment) |
| Volume control | slider | `Volume` | G050 (role), G085 (value) |
| Mute control | toggle button | `Mute` | G045 (checked) |
| Solo options | radio | `Bass`, `Treble`, `None` | G045 (checked), G050 (role) |
| Channel group | region | `Bass`, `Treble` | G055 (landmarks) |
| Confirmation | dialog | `Confirm`, with `OK` and `Cancel` buttons | G025 (appearance) |
| Status line | status | `Levels applied`, `Levels unchanged`, `Level out of range` | G040 |

Each implementation exposes the level twice, as a slider and as a
spinbutton, over the same model value: the slider is the pointer and
arrow-key projection, the spinbutton the typed one. A slider with no
own text is named by the label that precedes it in tree order, the
convention the adi2 bridge imposes
([its README](../../Apps/ToDoMVC/adi2/README.md)).

## Behaviour

- **Fresh start**: both channels at level 5, unmuted, solo `none`,
  status empty; no confirmation open.
- **Apply**: pressing `Apply` opens `Confirm`, asynchronously — the
  scenario that asserts it needs the bounded wait of G025, not a
  sleep. `OK` writes `mixer.state` and announces `Levels applied`;
  `Cancel` closes the dialog and changes nothing, leaving the model
  as it was.
- **Out of range**: a level typed above 10 or below 0 is refused
  before any confirmation opens — the field takes the `invalid`
  state, the status says `Level out of range`, and the focus stays on
  the refused field.
- **Mute**: toggles one channel, `checked` when muted; the two
  channels are independent.
- **Solo**: exclusive within the group — choosing `Bass` releases
  `Treble` and `None`.
- **Keyboard**: an arrow key on the focused slider moves the level by
  one step; Tab enters the `Solo` group and the arrows move inside
  it. Both are system-input tier actions
  ([S001](../specifications.md#s001--action-provenance)).
- **Close**: closing the window ends the instance; nothing is
  written (G095, cross-scenario lifetime as in ToDoMVC).

## Executable scenarios

The stories whose capability is absorbed today, so that the
application is testable from its first increment. They live in
`Apps/Mixer/docs/features/` once the app exists; this block is their
candidate text, and `bbt explain` reads every step of it.

```bbt
### Scenario: the mixer starts with its controls
- Given there is no file `mixer.state`
- When I run `./mixer`
- Then a window appears
- And there is a button named `Apply`

### Scenario: applying asks for a confirmation
- When I press the `Apply` button
- Then there is a dialog named `Confirm`

### Scenario: the instance ends with its window
- Then I close the window
```

## Deferred stories

Written only when their capability is absorbed, each one blocked by
exactly one open proposal:

| Story | Blocked by |
|---|---|
| the level increments with the spinbutton | G090, G050 |
| muting a channel is visible as a state | G045 (checked) |
| soloing a channel releases the others | G045, G050 |
| the confirmation appears after a bounded wait | G025 (`eventually`) |
| the status line announces the result | G040 |
| the focus returns to the refused level | G030 (focus), G060 (movement) |
| the arrows change the level, Tab enters the solo group | G060 (keyboard) |

Written: the story of the `Volume` slider moved out of this table —
the [volume_slider.md](../Apps/Mixer/docs/features/volume_slider.md)
of the witness, its capability absorbed (G085, cf.
[gui_features.md](../gui_features.md#g085--slider-value-setting)).

## Scope

One window, two channels, nine widgets, one state file. No second
screen, no list, no table.

## Non-goals

- lists, tables, edition: ToDoMVC's ground, not this app's;
- drag and drop ([G065](G065_drag_and_drop.md), gated) and region
  snapshots ([G070](G070_region_snapshots.md));
- pixel, colour or layout assertions;
- a product: `Apps/` holds CI-bound test targets, unpublished
  (cf. [backends.md](../backends.md)).

## Acceptance criteria

- Each story names the `[Gnnn]` ids it exercises, and no story is
  written for a capability that is not absorbed — the deferred table
  above is the queue, not a to-do list in the scenarios.
- The three implementations pass the same shared suite, through the
  same `make check` chain as ToDoMVC's; a deviation from the naming
  contract is documented in the implementation README, as the filters
  of the adi2 witness are.
- A fresh start is identical everywhere: `there is no file
  mixer.state` gives the same model, the same widget names.
- Rows for each `(backend, platform)` pair in the
  [GUI capability matrix](../gui_matrix.md).

## Constraints

- **The adi2 bridge stops at structure.** It serializes one text per
  widget, no accessible name, and only the `disabled` and `selected`
  states: no `checked`, no `valuenow`. Mute, solo and the two valued
  controls are therefore unrepresentable in the third projection as
  it stands. Either the probe gains a value and a checked state — and
  the app is the reason to do it — or the mixer is a gtk4 + webapp
  witness and the adi2 projection documents what it does not carry.
  Decide before the first story: it is a bridge change, not an app
  change.
- **Role words.** The gtk4 backend maps only the frozen MVP set
  (`button`, `textbox`, `dialog`, `list`, `listitem`); an unknown
  role never matches. `slider`, `spinbutton`, `radio`, `region` and
  `status` need G050 first, which is why the deferred table starts
  there.
- **One witness per backend, until the second application.** The
  rules used to bind each backend kind to one witness directory
  (`gtk4_WITNESS`, and so on). The axis now exists:
  `backends/Makefile` takes `APPLICATION=<app>` (an `Apps/`
  sub-directory, `ToDoMVC` by default), so
  `make -C backends check-gtk4 APPLICATION=Mixer` runs this app's
  suite. The name is not `APP`, which the witness Makefiles already
  use for their own binary.

## Increments

1. window, `Apply`, `Confirm` dialog, close: the three scenarios
   above, on gtk4 only, to prove the shape end to end;
2. the `Volume` slider on `Bass` — the page G085 asks for — and G085
   absorbed;
3. spinbutton, mute, solo, status: each one with its proposal;
4. the webapp and adi2 projections, once the adi2 decision above is
   taken.

## Open questions

- adi2: extend the probe (value + checked) or document the
  deviation?
- Does the confirmation dialog belong to the app at all, or does the
  app reuse its own window as the dialog (a modal on the same
  window)? G025 needs a dialog role, the app needs a confirmation:
  the cheapest is a real dialog, if all three toolkits can expose
  one.
- `None` as the released solo option: a radio option named `None`
  reads as a widget state to a scenario author; is `Off` better?
