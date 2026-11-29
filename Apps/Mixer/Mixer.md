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

A slider carries no text of its own: it is named by the label that
precedes it in tree order, which is also the convention the adi2
bridge imposes. The level is exposed twice, as a slider and as a
spinbutton, over the same model value: the slider is the pointer and
arrow-key projection, the spinbutton the typed one. Exactly one solo
option is active; `None` is the released state.

## Layout

The layout is the same in every implementation:

1. the **channel row**, at the top of the window, holds the two regions
   side by side — `Bass` on the left, `Treble` on the right — each with
   its `Volume` slider, its `Level` spinbutton and its `Mute` toggle,
   in that order;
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
        direction TB
        subgraph chans["channel regions, side by side"]
            direction LR
            subgraph ch_bass["region Bass"]
                direction TB
                vol_bass["slider<br/>Volume"] --- lvl_bass["spinbutton<br/>Level"] --- mute_bass["toggle<br/>Mute"]
            end
            subgraph ch_treble["region Treble"]
                direction TB
                vol_treble["slider<br/>Volume"] --- lvl_treble["spinbutton<br/>Level"] --- mute_treble["toggle<br/>Mute"]
            end
        end
        preset["listbox<br/>Presets"]
        solo["radio group<br/>Bass · Treble · None"]
        apply["button<br/>Apply"]
        bar["status line<br/>Levels applied"]
        chans --- preset
        preset --- solo
        solo --- apply
        apply --- bar
    end
    dlg["dialog Confirm<br/>OK · Cancel"]
    apply -.->|press| dlg
    linkStyle 0 stroke-width:0px
    linkStyle 1 stroke-width:0px
    linkStyle 2 stroke-width:0px
    linkStyle 3 stroke-width:0px
    linkStyle 4 stroke-width:0px
    linkStyle 5 stroke-width:0px
    linkStyle 6 stroke-width:0px
    linkStyle 7 stroke-width:0px
```

## Functionality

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
in its spinbutton; the two projections show the same model value. A
level typed out of range is refused before any confirmation opens: the
field takes the `invalid` state, the status line says `Level out of
range`, and the focus stays on the refused field. An arrow key on the
focused slider moves the level by one step.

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

