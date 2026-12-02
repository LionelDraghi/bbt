# Editor

A minimal text editor: a menu bar (`File`, `Navigate`, `Help`), one
multiline text field, and a status bar. Its subject matter is small on
purpose, and chosen where ToDoMVC and Mixer stop: **menus**, the
**accelerators** that fire or do not fire depending on where the focus
is, and **keyboard focus navigation** between the menu bar and a text
field, then into a dialog. Every implementation of this document — one
per toolkit, in this repository a GTK 4 one, a web one and one over a
third-party bridge — must satisfy it, and the scenarios of the
[Features](#features) chapter are its executable form: an
implementation is correct when those scenarios pass.

The scenarios use GUI steps that bbt does not implement yet: the
proposed entries [G025](../../docs/proposed/G025_dialog_eventually.md),
[G030](../../docs/proposed/G030_text_fields_focus.md) and
[G060](../../docs/proposed/G060_focus_navigation.md), and two entries
this witness introduces, G100 (menus) and G105 (accelerators), not yet
specified in `docs/proposed/`. The
[Vocabulary status](#vocabulary-status) chapter says, step form by step
form, what runs today and what does not; the document is the
specification the implementations and the vocabulary work must satisfy,
not a runnable suite yet.

This document is organized by what can be checked while reading, then
by what can be checked by running:

| Chapter | Nature |
|---|---|
| [Layout](#layout) | structural; diagrammatic, not asserted by a scenario |
| [Appearance](#appearance) | styling; deliberately left to the implementation |
| [Widget naming contract](#widget-naming-contract) | normative: the names scenarios address |
| [Behaviour](#behaviour) | normative prose, the intent behind the features |
| [Features](#features) | normative and executable: the scenarios |
| [Vocabulary status](#vocabulary-status) | which step forms are implemented, proposed or new |
| [Traceability](#traceability) | which capability each feature exercises |

## Layout

One window, three horizontal bands:

1. the **menu bar**, at the top, holds the `File`, `Navigate` and
   `Help` menus;
2. the **body** holds the multiline `Text` field, filling the remaining
   space;
3. the **footer**, at the bottom, is the status bar: the last row of
   the window, spanning its width. It shows the buffer's file name,
   the caret position (`Ln L, Col C`) and, when the document holds
   unsaved changes, the word `modified`.

Two dialogs may appear over the window, both modal for the focus:

- the `Go to Line` dialog, opened from the `Navigate` menu or by the
  `Ctrl+G` accelerator: a `Line number` field, a `Go` button and a
  `Cancel` button;
- the `Open File` dialog, opened from the `File` menu or by the
  `Ctrl+O` accelerator: a `File name` field, an `Open` button and a
  `Cancel` button.

```mermaid
%%{init: {'theme':'base'}}%%
flowchart TB
    subgraph win["window — Editor"]
        direction TB
        menubar["menu bar: File · Navigate · Help"]
        body["textbox (multiline)<br/>Text"]
        bar["footer: status bar<br/>file name · Ln L, Col C · modified"]
        menubar --- body
        body --- bar
    end
    dlg["dialog — Go to Line<br/>textbox Line number · buttons Go, Cancel"]
    opn["dialog — Open File<br/>textbox File name · buttons Open, Cancel"]
    win -.-> dlg
    win -.-> opn
    linkStyle default stroke-width:0px
```

## Appearance

Nothing here is asserted by a scenario, and nothing here may be used to
recognize a widget: the layout and the styling are guidance, the
[widget naming contract](#widget-naming-contract) is the interface.

- the text field shows the document with one line per document line;
- the status bar is the only place where the caret position and the
  modified state are displayed;
- the interface is **stable**: no control appears, disappears or moves
  because the document is empty or modified. The dialogs are the only
  surfaces that appear and disappear, and they take the focus with
  them.

## Widget naming contract

A scenario addresses a widget by its **role** and its **accessible
name**, never by a position, a color or a pixel. Each implementation
must expose exactly these:

| Widget | Role | Accessible name |
|---|---|---|
| Window | window | `Editor` |
| Menu bar | menubar | `Main menu` |
| File menu | menu | `File` |
| Navigate menu | menu | `Navigate` |
| Help menu | menu | `Help` |
| New item | menuitem | `New` |
| Open item | menuitem | `Open...` |
| Save item | menuitem | `Save` |
| Quit item | menuitem | `Quit` |
| Go to Line item | menuitem | `Go to Line...` |
| About item | menuitem | `About` |
| Document field | textbox | `Text` (multiline) |
| Go to Line dialog | dialog | `Go to Line` |
| Line number field | textbox | `Line number` |
| Validation control | button | `Go` |
| Dialog dismissal control | button | `Cancel` |
| Open File dialog | dialog | `Open File` |
| File name field | textbox | `File name` |
| Open control | button | `Open` |
| Open dismissal control | button | `Cancel` |
| Status bar | status | `Status` |

`Cancel` is the dismissal control of both dialogs: pressing it, or
pressing `Escape` while the dialog has the focus, closes the dialog
without any effect on the document.

## Behaviour

### The document

The editor edits one buffer at a time. A fresh application starts with
an empty buffer, not attached to any file: saving it writes the file
`document.txt` in the working directory. Opening a file replaces the
buffer with the file's content, with the caret at `Ln 1, Col 1` and
the focus back on the `Text` field; the buffer then saves to the file
it was loaded from. The `New` item
empties the buffer and detaches it from any file: saving after `New`
writes `document.txt` again.

The status bar shows the buffer's file name — `document.txt` on a
fresh application, the loaded file after an Open —, then the caret
position, one-based: `Ln 1, Col 1` on a fresh application. Typing
moves the caret; `Go to Line` moves it to the start of the requested
line. The word `modified` follows the position from the first unsaved
change until the buffer is saved; saving, opening or `New` clears it.

### The menus

Pressing a menu in the menu bar opens it and shows its items;
pressing an item triggers its action and closes the menu. The menu
actions are:

- `File`: `New`, `Open...`, `Save`, `Quit`;
- `Navigate`: `Go to Line...`;
- `Help`: `About`.

`Quit` closes the application window. `About` opens a dialog that
carries the application name and closes on its dismissal control or on
`Escape`; its content is otherwise not asserted by any scenario.

### Keyboard navigation and the focus

The `Text` field has the focus when the application starts, and the
focus returns to it whenever a menu or a dialog closes without an
action that moves it elsewhere.

- `F10` moves the focus to the menu bar (the toolkit convention this
  witness pins; the webapp projection may map it to its own
  convention, as long as the focus lands on `Main menu`);
- with the focus on the menu bar, `Right` and `Left` move between the
  menus, wrapping around from `Help` back to `File` and from `File`
  back to `Help`;
- `Down` on a menu opens it and moves the focus to its first item;
  `Up` and `Down` then move between the items;
- `Escape` closes an open menu and returns the focus to the `Text`
  field.

While a menu is open, `Right` and `Left` also switch menus, closing the
open one: the navigation does not require closing a menu first.

### Accelerators

Five accelerators are bound to the menus: `Ctrl+N` (New), `Ctrl+O`
(Open), `Ctrl+S` (Save) and `Ctrl+G` (Go to Line) fire their `File` or
`Navigate` action, and `F1` opens the `Help` menu, with the focus on
it, as if the menu had been pressed. An accelerator fires when the
focus is anywhere in the
main window — the text field, the menu bar — and never fires while a
dialog has the focus: a key pressed inside a dialog is dialog-scoped,
and must not trigger a window-scoped accelerator. `Ctrl+S` while the
`Go to Line` dialog has the focus does nothing: the document stays
modified, and nothing is written. This focus dependence is the main
subject matter of this witness.

Inside a dialog, `Enter` in a field validates the dialog (as its
validation button does), and `Escape` cancels it.

### Go to Line

`Go to Line` moves the caret to the start of the requested line: line
`2` in a three-line document shows `Ln 2, Col 1`. A number greater
than the number of lines goes to the last line, not refused. The
dialog validates on `Go` and on `Enter` in the `Line number` field,
and cancels on `Escape` and on `Cancel`, in both cases returning the
focus to the `Text` field with the caret where it was.

## Features

The first scenario starts the application; every scenario then chains
on the same instance, and the last scenario of the document closes the
window. A scenario that needs a pristine buffer resets it with `New`
(`Ctrl+N`) instead of relaunching. The steps are normative; the prose
above says why they are what they are.

The scenarios use step forms that bbt does not implement yet; see
[Vocabulary status](#vocabulary-status).

### Feature: Launching the editor

#### Scenario: the editor opens on an empty document

- Given there is no file `document.txt`

- When I run `./editor`

- Then a window named `Editor` appears
- And there is a menu named `File`
- And there is a menu named `Navigate`
- And there is a menu named `Help`
- And there is a textbox named `Text`
- And the `Text` textbox is empty
- And the focus is on the `Text` textbox
- And the `Status` status contains `document.txt Ln 1, Col 1`

#### Scenario: the File menu holds its items

- Given the focus is on the `Text` textbox
  (left there by the launch scenario)

- When I press the `File` menu

- Then the `File` menu contains a `New` menuitem
- And the `File` menu contains an `Open...` menuitem
- And the `File` menu contains a `Save` menuitem
- And the `File` menu contains a `Quit` menuitem
- When I press the key `Escape`
- Then the focus is on the `Text` textbox

#### Scenario: the Navigate menu holds its items, and F1 opens the Help menu

- Given the focus is on the `Text` textbox

- When I press the `Navigate` menu

- Then the `Navigate` menu contains a `Go to Line...` menuitem
- When I press the key `Escape`
- Then the focus is on the `Text` textbox
- When I press the key `F1`
- Then the focus is on the `Help` menu
- And the `Help` menu contains an `About` menuitem
- When I press the key `Escape`
- Then the focus is on the `Text` textbox

### Feature: Editing and saving

#### Scenario: typing marks the document modified

- Given the focus is on the `Text` textbox

- When I type `Hello, world!` into the `Text` textbox
- Then the `Status` status contains `modified`

#### Scenario: Save from the menu writes the buffer and clears the state

- When I press the `File` menu
- And I press the `Save` menuitem

- Then the file `document.txt` contains `Hello, world!`
- And the `Status` status does not contain `modified`

#### Scenario: the Ctrl+S accelerator saves from the text field

- When I type `Second line` into the `Text` textbox
- And I press the key combination `Ctrl+S`

- Then the file `document.txt` contains `Second line`
- And the `Status` status does not contain `modified`

#### Scenario: Open replaces the buffer with the file content

- Given the file `other.txt` containing `Loaded content`

- When I press the `File` menu
- And I press the `Open...` menuitem

- Then a `Open File` dialog eventually appears
- And the focus is on the `File name` textbox
- When I enter `other.txt` into the `File name` textbox
- Then the `Text` textbox contains `Loaded content`
- And the focus is on the `Text` textbox
- And the `Status` status contains `other.txt Ln 1, Col 1`
- And the `Status` status does not contain `modified`

### Feature: The Go to Line dialog

#### Scenario: Ctrl+G opens the dialog with the focus in its field

- Given the focus is on the `Text` textbox

- When I press the key combination `Ctrl+N`
  (New resets the buffer instead of relaunching the editor)

- Then the `Status` status contains `document.txt Ln 1, Col 1`
- When I type the following into the `Text` textbox
~~~
line 1
line 2
line 3
~~~

- Then the `Status` status contains `document.txt Ln 3, Col 7`
- When I press the key combination `Ctrl+G`
- Then a `Go to Line` dialog eventually appears
- And the focus is on the `Line number` textbox

#### Scenario: validating moves the caret and closes the dialog

- When I enter `2` into the `Line number` textbox

- Then the `Status` status contains `document.txt Ln 2, Col 1`
- And the focus is on the `Text` textbox

#### Scenario: a line number beyond the end goes to the last line

- When I press the key combination `Ctrl+G`
- And I enter `99` into the `Line number` textbox

- Then the `Status` status contains `document.txt Ln 3, Col 1`
- And the focus is on the `Text` textbox

#### Scenario: Escape cancels and returns the focus with the caret unchanged

- When I press the key combination `Ctrl+G`
- And I press the key `Escape`

- Then the focus is on the `Text` textbox
- And the `Status` status contains `document.txt Ln 3, Col 1`

### Feature: Accelerators depend on the focus

#### Scenario: the Save accelerator does not fire while the dialog has the focus

- Given there is no file `document.txt`
- And the focus is on the `Text` textbox
  (the three unsaved lines of the Go to Line feature are the
  unsaved content; erasing the file makes the check below meaningful)

- When I press the key combination `Ctrl+G`
- And I press the key combination `Ctrl+S`

- Then the file `document.txt` does not exist
- And the `Status` status contains `modified`
- When I press the key `Escape`
- Then the focus is on the `Text` textbox

#### Scenario: the Save accelerator fires again once the dialog is closed

- When I press the key combination `Ctrl+S`

- Then the file `document.txt` contains `line 1`
- And the file `document.txt` contains `line 3`
- And the `Status` status does not contain `modified`

### Feature: Keyboard navigation in the menu bar

#### Scenario: F10 moves the focus to the menu bar, and arrows move between menus

- Given the focus is on the `Text` textbox

- When I press the key `F10`
- Then the focus is on the `Main menu` menubar
- When I press the key `Right`
- Then the focus is on the `Navigate` menu
- When I press the key `Right`
- Then the focus is on the `Help` menu
- When I press the key `Right`
- Then the focus is on the `File` menu
  (wrap-around from Help to File)
- When I press the key `Left`
- Then the focus is on the `Help` menu
- When I press the key `Escape`
- Then the focus is on the `Text` textbox

#### Scenario: Down opens the focused menu and moves into its items

- Given the focus is on the `Text` textbox

- When I press the key `F10`
- And I press the key `Down`

- Then the focus is on the `New` menuitem
- When I press the key `Down`
- Then the focus is on the `Open...` menuitem
- When I press the key `Down`
- Then the focus is on the `Save` menuitem
- When I press the key `Left`
- Then the focus is on the `About` menuitem
  (Left switches menus while a menu is open, wrapping to Help)
- When I press the key `Escape`
- Then the focus is on the `Text` textbox
- Then I close the window

## Vocabulary status

The scenarios above use three tiers of step forms; this chapter is the
reading key, not a specification.

| Tier | Step forms | Where specified |
|---|---|---|
| implemented | `a window named <name> appears`; `there is a textbox named`; `I press the <name> <role>` (menus, menu items, buttons); `I type` / `I enter ... into the <name> textbox`; `the <name> textbox is empty`; `I close the window`; the file steps | `docs/gui_features.md` (G005, G015, G020, G035, G095) and the CLI grammar |
| proposed | `a <name> dialog eventually appears` (G025); `the focus is on the <name> <role>` (G030); `I press the key <key>` and the focus-movement assertions (G060) | `docs/proposed/` |
| new, this witness | `the <name> menu contains a <name> menuitem` (G100, menus); `I press the key combination <combo>` and the focus-dependence semantics (G105, accelerators); the `status` role and `the <name> status contains <value>` (widget-scoped content, the established slider-value form of G015); `the <name> textbox contains <text>` (field content assertion) | nowhere yet: to be proposed in `docs/proposed/` |

G100 and G105 are introduced by this document, with the semantics the
[Behaviour](#behaviour) chapter fixes: menu roles and containment
(G100), accelerator key combinations and their focus scoping (G105).
The field-content assertion (`the Text textbox contains`) may fall
under a future generalization of G010; the wording is provisional.

The document cannot run end-to-end today: the proposed and new forms
fail at parse or execution time. It becomes runnable tier by tier, as
the vocabulary lands and the backend columns of the
[GUI capability matrix](../../docs/gui_matrix.md) move from `no` to
`yes`.

## Traceability

The other way round than the features: one row per capability, as
defined in `docs/gui_features.md` and `docs/proposed/`, naming the
features that exercise it.

| Capability | Exercised by | Step forms |
|---|---|---|
| G005 launch and window observation | launching | `When I run`, `a window named Editor appears` |
| G015 widget by role and name, and its content | launching, editing and saving, go to line | `there is a menu named`, `there is a textbox named`, `the Status status contains` |
| G020 press an action on a control | launching, editing and saving | `I press the <name> menu`, `I press the <name> menuitem` |
| G025 dialog appearance, with bounded waiting | editing and saving (Open), go to line, accelerators | `a <name> dialog eventually appears` |
| G030 text fields and focus | launching, go to line, accelerators, keyboard navigation | `the focus is on the <name> <role>` |
| G035 type text into a field, and enter it | editing and saving, go to line | `I type ... into the <name> textbox`, `I enter ... into the <name> textbox` |
| G060 focus and keyboard navigation | launching, keyboard navigation | `I press the key <key>` |
| G095 close the window | the last scenario | `I close the window` |
| G100 menus, menu bar and menu items (new) | launching, editing and saving, keyboard navigation | `the <name> menu contains a <name> menuitem` |
| G105 accelerators and their focus scoping (new) | launching, editing and saving, go to line, accelerators | `I press the key combination <combo>`, `I press the key F1` |
| file content (CLI grammar) | editing and saving, accelerators | `the file <name> contains`, `the file <name> does not exist` |
