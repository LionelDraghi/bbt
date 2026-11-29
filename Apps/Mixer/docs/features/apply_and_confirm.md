# Story: The user applies the levels

The window and its `Apply` control are exposed and named per the
[widget naming contract](../../Mixer.md). The confirmation is the
app's first asynchronous behaviour: the dialog is created by the
press, not with the window. The first increment implements the window,
the `Apply` control and the `Confirm` dialog; the levels themselves,
their slider and spinbutton, and the status line arrive with the
vocabulary that addresses them.

(specs: [G005](../../../../docs/gui_features.md#g005--launch-and-window-observation),
[G015](../../../../docs/gui_features.md#g015--button-by-accessible-name-with-enabled-state),
[G020 press](../../../../docs/gui_features.md#g020--press-action-on-a-control),
[G095](../../../../docs/gui_features.md#g095--window-close-and-cross-scenario-application-lifetime);
the bounded wait of the dialog step is
[G025](../../../../docs/proposed/G025_dialog_eventually.md), still proposed)

## Scenario: The mixer starts with its controls

- Given there is no file `mixer.state`

- When I run `./mixer`

- Then a window appears
- And there is a button named `Apply` [G015]

## Scenario: Applying asks for a confirmation

The application launched by the previous scenario is still running:
the scenarios of a story chain on the same instance (G095).

- When I press the `Apply` button [G020]

- Then there is a dialog named `Confirm` [G015]

The dialog carries the decision: the story does not accept it, it
cancels, so that the model stays as it was and the application goes
back to its single window.

- When I press the `Cancel` button [G020]
  
- Then there is a window named `Mixer`

The story is done with the application: its window is closed
explicitly (G095).

## Scenario: The instance ends with its window

- Then I close the window
