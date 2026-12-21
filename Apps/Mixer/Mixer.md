# Mixer

A two-channel mixer used as a GUI witness app for the valued widgets:
a level exposed as a slider and as a spinbutton, a mute state, an
exclusive solo group, a confirmation dialog and a status line. Every
bbt backend implementation (see `gtk4/`, and `web/`, `adi2/` when they
exist) must satisfy this specification, and its scenarios are the
executable form of the requirements below.

The GUI vocabulary requirements the app exercises (launch, window and
widget lookup, state, press, dialog, value, focus...) are defined in
`docs/specifications.md`, section GUI: this application is their
witness, not a requirement source. Where ToDoMVC carries structure
(lists, items, text, edition), this app carries values and states.

The application is specified under `docs/proposed/mixer_witness_app.md`
until its first increment is reviewed; that proposal also states which
capability gates each control.

## Layout

The layout is the same in every implementation:

1. the **channel row**, at the top of the window, holds the two regions
   side by side — `Bass` on the left, `Treble` on the right — each with
   its `Volume` slider, its `Level` spinbutton and its `Mute` toggle,
   in that order; the sliders are vertical, as a mixing table's are;
2. under it, the **preset list**: a choice list named `Presets`, whose
   options `Flat`, `Vocal` and `Loud` set both channels at once;
3. then the **solo group**: one exclusive choice over `Bass`, `Treble`
   and `None`, the single value the model persists;
4. then the `Apply` control, the only way to reach the model, since
   nothing is written before the confirmation is accepted;
5. the **status line** is the last row of the window.

`Confirm` is not part of the window: it opens above it when `Apply` is
pressed, holding its `OK` and `Cancel` buttons.

```mermaid
%%{init: {'theme':'base'}}%%
flowchart TB
    subgraph win["window — Mixer"]
        subgraph ch_bass["region Bass"]
            vol_bass["slider<br/>Volume"] --- lvl_bass["spinbutton<br/>Level"] --- mute_bass["toggle<br/>Mute"]
        end
        subgraph ch_treble["region Treble"]
            vol_treble["slider<br/>Volume"] --- lvl_treble["spinbutton<br/>Level"] --- mute_treble["toggle<br/>Mute"]
        end
        preset["listbox<br/>Presets"]
        solo["radio group<br/>Bass · Treble · None"]
        apply["button<br/>Apply"]
        bar["status line<br/>Levels applied"]
        ch_bass --- preset
        ch_treble --- preset
        preset --- solo
        solo --- apply
        apply --- bar
    end
    dlg["dialog Confirm<br/>OK · Cancel"]
    apply -.->|press| dlg
    linkStyle default stroke-width:0px
```

## Appearance

Nothing here is asserted by a scenario, and nothing here may be used to
recognize a widget: the layout and the styling are guidance, the
[widget naming contract](#widget-naming-contract) is the interface.

- the two channels are framed regions with a visible title, `Bass` and
  `Treble`, side by side;
- the sliders are vertical, as a mixing table's are, their graduations
  marking the scale from 0 to 10 and the current value shown beside
  the control;
- the status line is the last row of the window, and the only place
  where announcements are displayed;
- the exact colors are a per-implementation choice, as long as the two
  channels stay distinguishable in the default theme;
- the `Confirm` dialog opens above the window and is the only surface
  that appears and disappears.

## Widget naming contract

The scenarios rely on semantic widgets only — role + accessible name —
never on positions or pixels. Each implementation must expose:

| Widget | Role | Accessible name |
|---|---|---|
| Window | window | `Mixer` |
| Apply control | button | `Apply` |
| Level field | spinbutton | `Level` |
| Volume control | slider | `Volume` |
| Mute control | toggle button | `Mute` |
| Preset list | listbox | `Presets`, its options `Flat`, `Vocal`, `Loud` |
| Solo options | radio | `Bass`, `Treble`, `None` |
| Channel group | region | `Bass`, `Treble` |
| Confirmation | dialog | `Confirm`, with `OK` and `Cancel` buttons |
| Status line | status | the announced text (see below) |

A control is addressed by its role and accessible name; when two
regions carry the same name, the step adds the scope clause `in the
`Bass` region` — `the `Volume` slider in the `Treble` region contains
`8`` — so that no scenario depends on tree order.

A slider carries no text of its own: it is named by the label that
precedes it in tree order, which is also the convention the adi2
bridge imposes. The level is exposed twice, as a slider and as a
spinbutton, over the same model value: the slider is the pointer and
arrow-key projection, the spinbutton the typed one. Exactly one solo
option is active; `None` is the released state.

## Behavior

A fresh app holds two channels, `Bass` and `Treble`, both at level 5,
unmuted, with `None` soloed, and an empty status line. Nothing is
written before a change is accepted.

```bbt
### Scenario: fresh app exposes its window and its Apply control
- Given there is no file `mixer.state`
- When I run `./mixer`
- Then a window appears
- And there is a button named `Apply`
```

### Apply and confirmation

Pressing `Apply` opens the `Confirm` dialog, asynchronously: a scenario
asserts it appears, waiting bounded (G025). `OK` writes the model to
`mixer.state` and announces `Levels applied`; `Cancel` closes the
dialog and changes nothing.

```bbt
### Scenario: applying asks for a confirmation
- When I press the `Apply` button
- Then there is a dialog named `Confirm`
```

### Level

Each channel carries a level from 0 to 10, set by its slider or typed
in its spinbutton; the two projections show the same model value. The
slider's graduations mark the scale from 0 to 10, and its current
value shows beside the control, so the level needs no label of its
own. A level typed out of range is refused before any confirmation
opens: the field takes the `invalid` state, the status line says
`Level out of range`, and the focus stays on the refused field. An
arrow key on the focused slider moves the level by one step.

### Presets

`Presets` is the application's choice list, and its purpose is the one
a list of named configurations serves: one click for a whole panel —
`Flat` sets both levels to 5 and unmutes both channels, `Vocal` favors
the treble channel, `Loud` sets both to 10. Exactly one option is the
selected one: the preset the channels currently match, and no option
at all once the user moves a control away from it. This is what the
`listbox`/`option` pair and the `is selected` state exist for: a list
of choices, one of them marked, told apart from a plain `list` — which
is what `To do`/`Done` are — by the selection its items carry.

A preset is a change like any other: it opens no confirmation by
itself, and reaches the persisted model through `Apply`.

### Mute and solo

`Mute` toggles one channel independently of the other, `checked` while
the channel is muted. `Solo` is exclusive within its group: choosing
`Bass` releases `Treble` and `None`. Both are user-visible states, not
attributes.

### Persistence

`mixer.state` in the current directory holds one line per fact:
`C <channel> <level>` for a channel's level, `M <channel>` for a muted
channel (absent when unmuted), and `S <option>` for the solo option
(`none` for the released state). It is written when the confirmation
is accepted, never on exit: an unconfirmed change is lost, and a
restart shows the last accepted model.

## Features

Each feature below is a story of its own: its scenarios chain on the
same instance, and a story that ends the application closes its window
explicitly (G095). The steps are normative; the prose above says why
they are what they are.

### Feature: Applying the levels

#### Scenario: the mixer starts with its controls

The first scenario states the composition the designer drew: the
window holds the two channels, each one a named region with its valued
controls, then the preset choice and the `Apply` control. Both channels
carry the same names, so a lookup resolves the first one in tree order —
the `Bass` channel — unless the step says which region it means: the
scope clause `in the `Bass` region` restricts the lookup to that
region's subtree, which is what makes one channel's level readable and
settable on its own.

- Given there is no file `mixer.state`

- When I run `./mixer`

- Then a window appears
- And there is a region named `Bass` [G015]
- And there is a region named `Treble` [G015]
- And the `Bass` region contains the `Volume` slider [G015]
- And the `Bass` region contains the `Level` spinbutton [G015]
- And the `Treble` region contains the `Volume` slider [G015]
- And the `Treble` region contains the `Level` spinbutton [G015]
- And there is a listbox named `Presets` [G015]
- And the `Flat` option is selected [G045]
- And the `Volume` slider in the `Bass` region contains `5` [G080]
- And the `Volume` slider in the `Treble` region contains `5`
- And the `Level` spinbutton in the `Bass` region contains `5` [G080]
- And the `Level` spinbutton in the `Treble` region contains `5`
- And there is a button named `Apply` [G015]

#### Scenario: applying asks for a confirmation

The application launched by the previous scenario is still running:
the scenarios of a story chain on the same instance (G095).

- When I press the `Apply` button [G020]

- Then there is a dialog named `Confirm` [G015]

The dialog carries the decision: the story does not accept it, it
cancels, so that the model stays as it was and the application goes
back to its single window.

- When I press the `Cancel` button [G020]

- Then there is no more a dialog named `Confirm` [G015]

What the scenario states is the dismissal, not the window behind it:
the dialog is gone, which is the user-visible effect of `Cancel`, and
the negated lookup is the step for it.

The story is done with the application: its window is closed
explicitly (G095).

#### Scenario: Preset levels

Choosing a preset is a whole-panel change: one option sets both
channels at once, and both projections of a level follow, since the
slider and the spinbutton read the same model value. `Loud` puts both
channels at the top, `Vocal` favors the treble one — which is what a
preset is for, and the reason the choice list is the app's own control
rather than a saved file.

- When I select the `Loud` option [G020]

- Then the `Volume` slider contains `10` [G080]
- And the `Level` spinbutton contains `10` [G080]
- And the `Loud` option is selected [G045]
- And the `Flat` option is not selected [G045]
- And the `Vocal` option is not selected [G045]

`Vocal` is the preset the two channels no longer share a level in, so
each channel is read in its own region: `Bass` at 3, `Treble` at 8 —
the pair the preset exists for.

- When I select the `Vocal` option [G020]

- Then the `Volume` slider in the `Bass` region contains `3` [G080]
- And the `Volume` slider in the `Treble` region contains `8` [G080]
- And the `Level` spinbutton in the `Bass` region contains `3` [G080]
- And the `Level` spinbutton in the `Treble` region contains `8` [G080]
- And the `Vocal` option is selected [G045]
- And the `Loud` option is not selected [G045]
- And the `Flat` option is not selected [G045]

#### Scenario: setting one volume with the slider

The set targets one channel: the `Bass` level goes to 7 and the
`Treble` one, which `Vocal` left at 8, does not move — the two
channels are independent, and the scope clause is what states it.

- When I set the `Volume` slider in the `Bass` region to `7` [G085]

- Then the `Level` spinbutton in the `Bass` region contains `7`
- And the `Volume` slider in the `Treble` region still contains `8`

#### Scenario: the level updates with the spinbutton

- When I increment the `Level` spinbutton in the `Bass` region [G090]

- Then the `Volume` slider in the `Bass` region contains `8`

- When I decrement the `Level` spinbutton in the `Bass` region [G090]

- Then the `Volume` slider in the `Bass` region contains `7`

## Traceability

The other way round than the features: one row per capability of the
GUI vocabulary, as defined in `docs/gui_features.md` and
`docs/proposed/`, naming the features that exercise it. This is a
record of what the application witnesses, not a requirement of this
document: an implementation satisfies Mixer without knowing those
identifiers.

| Capability | Exercised by | Step forms |
|---|---|---|
| G005 launch and window observation | every feature | `When I run`, `a window appears` |
| G015 widget by role and name, and its content | applying the levels | `there is a <role> named`, `the <name> region contains`, `there is no more a dialog named` |
| G020 press an action on a control | applying, presets | `I press the <name> <role>`, `I select the <name> option` |
| G025 dialog appearance, with bounded waiting | applying | `there is a dialog named`, waited for with a bounded deadline |
| G045 widget states | presets, mute and solo | `the <name> option is selected`, `is not selected`, `is checked` |
| G080 valued widget content | presets, setting one volume, spinbutton | `the <name> slider contains`, `the <name> spinbutton contains` |
| G085 slider value set | setting one volume | `I set the <name> slider ... to <value>` |
| G090 spinbutton stepping | the level updates with the spinbutton | `I increment` / `I decrement the <name> spinbutton` |
| G095 close the window | the last scenario | `I close the window` |
