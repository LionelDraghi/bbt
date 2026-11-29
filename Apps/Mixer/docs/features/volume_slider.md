# Story: The volume moves with the slider

The `Volume` slider of the `Bass` channel is the valued widget G085
asks for: a GtkScale over the channel level, named by the label that
precedes it in tree order, its current value the one the AT-SPI Value
interface sets and reads.

The set step of the story is the semantic one: the backend's Value
interface set, not a drag or a key injection. Whatever the toolkit
does when its user moves the control — the value-changed emission, the
label refresh, the model update — is the application's own reaction to
the value change, and the scenario asserts the model, not the pixels.

## Scenario: The volume moves with the slider

- Given there is no file `mixer.state`

- When I run `./mixer`

- And I set the `Volume` slider to `7` [G085]

- Then the window contains `Bass — level 7`
