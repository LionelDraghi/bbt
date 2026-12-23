# ToDoMVC

A two-list todo application: the tasks still to be done, the tasks
done, one selection, one persisted model. Its subject matter is small
on purpose — a real, everyday application, stateful enough (two lists,
selection, edition, two-state controls, persistence) to pin down the
whole behavior of a user interface, whatever its toolkit. Every
implementation of this document — one per toolkit, in this repository
a GTK 4 one, a web one and one over a third-party bridge — must satisfy
it, and the scenarios of the [Behavior](#behavior) chapter are its
executable form: an implementation is correct when those scenarios
pass.

The functional requirements derive from the
[TodoMVC application spec](https://github.com/tastejs/todomvc),
chapter *Functionality*, adapted where a semantic (role and name)
vocabulary cannot express a pixel-level interaction.

Each theme below opens with what is being tested and why, then gives
its scenarios with the reason for each group of steps: the intent and
the executable form live side by side, and reading a scenario is enough
to understand what it checks.

- [Layout](#layout)
- [Appearance](#appearance)
- [Widget naming contract](#widget-naming-contract)
- [Behavior](#behavior)
  - [Adding a task](#adding-a-task)
    - [the creation line is ready for a new task](#scenario-the-creation-line-is-ready-for-a-new-task)
    - [the user adds a task](#scenario-the-user-adds-a-task)
    - [the user adds several tasks, and validating the field creates one](#scenario-the-user-adds-several-tasks-and-validating-the-field-creates-one)
    - [a duplicate title is refused](#scenario-a-duplicate-title-is-refused)
  - [Completing a task](#completing-a-task)
    - [a completed todo moves to the Done list](#scenario-a-completed-todo-moves-to-the-done-list)
    - [completing several tasks](#scenario-completing-several-tasks)
  - [Purging completed tasks](#purging-completed-tasks)
    - [forget deletes the done todos for good](#scenario-forget-deletes-the-done-todos-for-good)
    - [a purged todo never comes back](#scenario-a-purged-todo-never-comes-back)
  - [Editing a task](#editing-a-task)
    - [the edition actions wait for a selection](#scenario-the-edition-actions-wait-for-a-selection)
    - [the user edits the second item, and that one is edited](#scenario-the-user-edits-the-second-item-and-that-one-is-edited)
  - [Deleting a task](#deleting-a-task)
    - [delete removes the selected todo and selects the next one](#scenario-delete-removes-the-selected-todo-and-selects-the-next-one)
    - [deleting the last of the list clears the selection](#scenario-deleting-the-last-of-the-list-clears-the-selection)
  - [Showing the done list](#showing-the-done-list)
    - [the done zone follows the show control](#scenario-the-done-zone-follows-the-show-control)
    - [unchecking show clears a selection held by the done zone](#scenario-unchecking-show-clears-a-selection-held-by-the-done-zone)
  - [Restarting](#restarting)
    - [the todos and the show state survive a restart](#scenario-the-todos-and-the-show-state-survive-a-restart)
- [Traceability](#traceability)

## Layout

One window, three horizontal bands, two zones in the middle one:

1. the **header**, at the top, holds the creation line — the `New task`
   textbox then the `Create` button — and the `Show Done List` control;
2. the **body** holds two zones side by side: the `To do` zone on the
   left, with the `Complete`, `Edit` and `Delete` buttons under its
   list, the `Done` zone on the right, with the `Forget` button under
   its list. Each zone is a visible frame carrying the list's own name
   as a title;
3. the **footer**, at the bottom, is the status bar: the last row of
   the window, spanning its width.

`Show Done List` is checked on a fresh application, the two zones then sharing
the width equally. Unchecked, the `Done` zone goes away as a whole —
title, list and frame — and the `To do` zone takes the whole width.
The zones are the only thing an interaction takes away.

```mermaid
%%{init: {'theme':'base'}}%%
flowchart TB
    subgraph win["window — ToDoMVC"]
        direction TB
        subgraph hdr["header"]
            direction LR
            todo_in["textbox<br/>New task"] --- create["button<br/>Create"] --- show["checkbox<br/>Show Done List"]
        end
        subgraph zone_todo["To do zone"]
            direction TB
            todo_list["list<br/>To do"] --- todo_ctl["buttons<br/>Complete · Edit · Delete"]
        end
        subgraph zone_done["Done zone"]
            direction TB
            done_list["list<br/>Done"] --- forget["button<br/>Forget"]
        end
        bar["footer: status bar<br/>N items left"]
        hdr --- zone_todo
        hdr --- zone_done
        zone_todo --- bar
        zone_done --- bar
    end
    linkStyle default stroke-width:0px
```

## Appearance

Nothing here is asserted by a scenario, and nothing here may be used to
recognize a widget: the layout and the styling are guidance, the
[widget naming contract](#widget-naming-contract) is the interface.

- each zone carries its name as a visible title and is framed, with a
  border color distinguishing the two zones and a minimal height, so
  that two empty zones still read as display zones on a fresh
  application;
- within a list, a todo title is aligned to the left, in its creation
  order, and a completed todo is rendered struck through wherever the
  toolkit supports rich text;
- the exact colors are a per-implementation choice, as long as the two
  zones and the two todo states stay distinguishable in the default
  theme;
- the interface is **stable**: no control appears, disappears or moves
  because a list is empty or because an item is selected. A control
  with no meaning in the current state — nothing selected, nothing
  completed, nothing to forget — stays in place and is *disabled*, with
  a visibly different aspect.

## Widget naming contract

A scenario addresses a widget by its **role** and its **accessible
name**, never by a position, a color or a pixel. Each implementation
must expose exactly these:

| Widget | Role | Accessible name |
|---|---|---|
| Window | window | `ToDoMVC` |
| New task field | textbox | `New task` (placeholder: `What needs to be done?`, a visual hint only) |
| Creation control | button | `Create` |
| Done zone display | checkbox | `Show Done List` |
| To do list | list | `To do` |
| Done list | list | `Done` |
| Item completion toggle | button | `Complete` |
| Item editing trigger | button | `Edit` |
| Item deletion control | button | `Delete` |
| Item editing field | textbox | `Edit todo` |
| Done purge | button | `Forget` |

`Complete`, `Edit` and `Delete` are *single* controls: they apply to the
selected todo, and never carry the item's title in their own name.
Selection is expressed by activating the todo's title, in the list that
holds it; the selected todo is highlighted.

## Behavior

The scenarios chain in document order: a scenario that needs a fresh
application relaunches it explicitly, and the following ones pick up
where the previous one left off. This is why a story's first scenario
erases `todos.state`, and why later scenarios can write a few steps
without restarting the application. A story ends by closing the
window.

### Adding a task

`New task` has the focus when the application starts. Validating the
entry appends a todo to the `To do` list and clears the field: pressing
`Create` trims the text first, and `enter` validates the field directly.
Empty text is refused: nothing is appended. Two todos cannot carry the
same title: a duplicate is refused the same way, leaving the list
unchanged.

#### Scenario: the creation line is ready for a new task

On a fresh application: the creation line is in place, the done zone is
shown, and both lists are empty.

- Given there is no file `todos.state`

- When I run `./todomvc`

- Then a window appears
- And there is a textbox named `New task`
- And there is a button named `Create`
- And the `Show Done List` checkbox is checked
- And there is a list named `To do`
- And the `To do` list is empty
- And there is a list named `Done`
- And the `Done` list is empty

#### Scenario: the user adds a task

- When I type `Buy milk` into the `New task` textbox

`type` writes the text into the field but does not validate it.

- And I press the `Create` button

`Create` trims the text, appends the todo and clears the field.

- Then the `To do` list contains `Buy milk`
- And the window contains `Buy milk`
- And the `Done` list is empty
- And the `New task` textbox is empty

#### Scenario: the user adds several tasks, and validating the field creates one

- When I enter `Water the plants` into the `New task` textbox

`enter` validates directly: the todo is appended without pressing
`Create`. The previous scenario's `Buy milk` is still there — scenarios
chain on the same instance.

- Then the `To do` list contains `Water the plants`
- And the `To do` list has `2` items
- When I press the `Create` button

The field is empty after `enter`: pressing `Create` now appends
nothing.

- Then the `To do` list has `2` items
- And the window contains `2 items left`

The status bar counts the active todos.

#### Scenario: a duplicate title is refused

- When I enter `Buy milk` into the `New task` textbox

A duplicate title is refused: the list is left unchanged.

- Then the `To do` list has `2` items
- And the `To do` list contains `Buy milk`
- Then I close the window

### Completing a task

Activating a todo's title selects it; `Complete`, `Edit` and `Delete`
stay disabled while the selection is empty. `Complete` toggles the
completion state of the selected todo: a todo still to be done moves to
the `Done` list, a completed one moves back to the `To do` list. The
status bar counts the remaining active todos.

#### Scenario: a completed todo moves to the Done list

- Given there is no file `todos.state`

- When I run `./todomvc`
- And I enter `Buy milk` into the `New task` textbox

One todo, and no selection yet.

- Then the `Complete` button is disabled

The selection actions wait for a selection.

- When I select the `Buy milk` listitem
- Then the `Complete` button is enabled

Activating the title selects the todo.

- When I press the `Complete` button
- Then the `To do` list is empty
- And the `Done` list contains `Buy milk`
- And the window contains `0 items left`

#### Scenario: completing several tasks

The same toggle applies to each selected todo, one after another.

- When I enter `Water the plants` into the `New task` textbox
- And I enter `Book the dentist` into the `New task` textbox

- Then the `To do` list has `2` items
- When I select the `Water the plants` listitem
- And I press the `Complete` button
- Then the `Done` list contains `Water the plants`
- And the `To do` list has `1` item
- And the window contains `1 item left`
- When I select the `Book the dentist` listitem
- And I press the `Complete` button
- Then the `Done` list contains `Book the dentist`
- And the `To do` list is empty
- And the window contains `0 items left`
- Then I close the window

### Purging completed tasks

`Forget` deletes the completed todos for good, including from the
persisted model: a purged todo never comes back, whatever the restart.
The `To do` list is not touched.

#### Scenario: forget deletes the done todos for good

- Given there is no file `todos.state`

- When I run `./todomvc`
- And I enter `Buy milk` into the `New task` textbox
- And I enter `Water the plants` into the `New task` textbox
- And I select the `Buy milk` listitem
- And I press the `Complete` button

`Buy milk` is completed; `Water the plants` is still active.

- Then the `Done` list contains `Buy milk`
- When I press the `Forget` button
- Then the `Done` list is empty
- And the `To do` list contains `Water the plants`

#### Scenario: a purged todo never comes back

The application is restarted: only what `Forget` left behind is
checked.

- When I close the application window
- When I run `./todomvc`

- Then the `Done` list is empty
- And the `To do` list contains `Water the plants`
- And the window does not contain `Buy milk`
- And I close the window

### Editing a task

`Edit` replaces the selected todo's rendering by the `Edit todo`
field, focused, holding the current title. The edition is committed
when the field is validated and when it loses the focus — activating
another title, for instance — and the committed text is trimmed:

| Committed edition | Effect |
|---|---|
| a new, unique title | the todo is renamed |
| empty text | the todo is deleted |
| another todo's title | refused: the previous title is restored |

Pressing `Edit` again while the edition is open cancels it, restoring
the previous title untouched. `Edit` and `Delete` stay disabled while
the selection is empty.

#### Scenario: the edition actions wait for a selection

- Given there is no file `todos.state`

- When I run `./todomvc`

- Then a window named `ToDoMVC` appears
- And the `Edit` button is disabled
- And the `Delete` button is disabled

#### Scenario: the user edits the second item, and that one is edited

Three todos, no selection: the edition actions wait.

- When I enter `Buy milk` into the `New task` textbox
- And I enter `Water the plants` into the `New task` textbox
- And I enter `Book the dentist` into the `New task` textbox

- Then the `Edit` button is disabled

Selecting the second todo enables the edition.

- When I select the `Water the plants` listitem
- Then the `Edit` button is enabled

`Edit` opens the `Edit todo` field holding the current title.

- When I press the `Edit` button
- Then there is a textbox named `Edit todo`

Typing a new title and then activating another todo commits the
edition when the field loses the focus.

- When I type `Water the roses` into the `Edit todo` textbox
- And I select the `Buy milk` listitem

Only the edited todo is renamed.

- Then the `To do` list contains `Water the roses`
- And the `To do` list does not contain `Water the plants`

- Then I close the window

### Deleting a task

`Delete` removes the selected todo for good, without asking for a
confirmation: the selection then moves to the next todo of the same
list, or is cleared when the list is now empty. Deleting never touches
the other list.

#### Scenario: delete removes the selected todo and selects the next one

- Given there is no file `todos.state`

- When I run `./todomvc`
- And I enter `Buy milk` into the `New task` textbox
- And I enter `Water the plants` into the `New task` textbox
- And I enter `Book the dentist` into the `New task` textbox
- When I select the `Water the plants` listitem
- And I press the `Delete` button

- Then the `To do` list has `2` items
- And the window does not contain `Water the plants`
- And the `Edit` button is enabled
  (the selection moved to the next todo, `Book the dentist`)

#### Scenario: deleting the last of the list clears the selection

Deleting the selected todo leaves the list empty of selection: the
actions disable themselves.

- When I select the `Book the dentist` listitem
- And I press the `Delete` button

- Then the `To do` list has `1` item
- And the `Edit` button is disabled
- Then I close the window

### Showing the done list

`Show Done List` is a two-state control: checked, both zones are
displayed; unchecked, the `Done` zone is collapsed as a whole — title,
list and frame. Unchecking clears a selection held by the `Done` zone
before collapsing it, so that a control never applies to a todo the
user cannot see. Its state is persisted like the todos (cf.
[Restarting](#restarting)).

#### Scenario: the done zone follows the show control

A completed todo is hidden as soon as the done zone collapses, and
brought back when it is shown again.

- Given there is no file `todos.state`

- When I run `./todomvc`
- And I enter `Buy milk` into the `New task` textbox
- And I select the `Buy milk` listitem
- And I press the `Complete` button

- Then the `Done` list contains `Buy milk`
- When I press the `Show Done List` checkbox
- Then the `Show Done List` checkbox is not checked
- And the window does not contain `Buy milk`
- When I press the `Show Done List` checkbox
- Then the `Show Done List` checkbox is checked
- And the `Done` list contains `Buy milk`

#### Scenario: unchecking show clears a selection held by the done zone

The selection dies with the zone: collapsing the done zone disables the
actions pointed at its todo.

- When I select the `Buy milk` listitem

- Then the `Delete` button is enabled
- When I press the `Show Done List` checkbox
- Then the `Delete` button is disabled
- When I press the `Show Done List` checkbox
- Then the `Edit` button is disabled
- And the `Done` list contains `Buy milk`
- Then I close the window

### Restarting

Todos, their completion state and the `Show Done List` state survive a
restart, in the implementation's own storage; an edition in progress
does not (restarting discards an unfinished edition), and a purged todo
is gone from the storage, not merely from the display.

#### Scenario: the todos and the show state survive a restart

One todo completed, one still active, and the done zone collapsed:
after a restart, the same state is expected.

- Given there is no file `todos.state`

- When I run `./todomvc`
- And I enter `Buy milk` into the `New task` textbox
- And I enter `Water the plants` into the `New task` textbox
- And I select the `Buy milk` listitem
- And I press the `Complete` button
- And I press the `Show Done List` checkbox

- Then the `Show Done List` checkbox is not checked

- When I close the application window

- When I run `./todomvc`
- Then the `To do` list contains `Water the plants`
- And the `To do` list has `1` item
- And the `Show Done List` checkbox is not checked
- And the window contains `1 item left`

- Then I close the window

## Traceability

The other way round than the behavior scenarios: one row per capability of the
GUI vocabulary, as defined in `docs/gui_features.md`, naming the
themes that exercise it. This is a record of what the application
witnesses, not a requirement of this document: an implementation
satisfies ToDoMVC without knowing those identifiers.

| Capability | Exercised by | Step forms |
|---|---|---|
| G005 launch and window observation | every theme | `When I run`, `a window appears`, `a window named ToDoMVC appears` |
| G010 text content of a window | adding, completing, purging, deleting, showing the done list, restarting | `the window contains`, `the window does not contain` |
| G015 widget by role and name, and its state | adding, completing, editing, deleting, showing the done list, restarting | `there is a <role> named`, `is enabled`, `is disabled` |
| G020 press an action on a control | every theme | `I press the <name> <role>`, `I select the <name> listitem` |
| G035 type text into a field, and enter it | every theme | `I type <text> into the <name> textbox`, `I enter <text> into the <name> textbox` |
| G045 the checked state of a two-state control | adding, showing the done list, restarting | `the Show Done List checkbox is checked`, `is not checked` |
| G080 list structure, content and emptiness | every theme | `there is a list named`, `the <name> list contains`, `is empty`, `has <n> items` |
| G095 close the window | every theme | `I close the window`, `I close the application window` |
