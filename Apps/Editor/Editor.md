# Editor

A minimal text editor: a menu bar (`File`, `Navigate`, `Help`), one
multiline text field, and a status bar. Its subject matter is small on
purpose, and chosen where ToDoMVC and Mixer stop: **menus**, the
**accelerators** that fire or do not fire depending on where the focus
is, and **keyboard focus navigation** between the menu bar and a text
field, then into a dialog. Every implementation of this document — one
per toolkit, in this repository a GTK 4 one, a web one and one over a
third-party bridge — must satisfy it, and the scenarios of the
[Behavior](#behavior) chapter are its executable form: an
implementation is correct when those scenarios pass.

Each theme below opens with what is being tested and why, then gives
its scenarios: the intent and the executable form live side by side.

- [Layout](#layout)
- [Appearance](#appearance)
- [Widget naming contract](#widget-naming-contract)
- [Behavior](#behavior)
  - [Launching the editor](#launching-the-editor)
    - [the editor opens on an empty document](#scenario-the-editor-opens-on-an-empty-document)
    - [the File menu holds its items](#scenario-the-file-menu-holds-its-items)
    - [the Navigate menu holds its items, and F1 opens the Help menu](#scenario-the-navigate-menu-holds-its-items-and-f1-opens-the-help-menu)
  - [Editing and saving](#editing-and-saving)
    - [typing marks the document modified](#scenario-typing-marks-the-document-modified)
    - [Save from the menu writes the buffer and clears the state](#scenario-save-from-the-menu-writes-the-buffer-and-clears-the-state)
    - [the Ctrl+S accelerator saves from the menu bar](#scenario-the-ctrls-accelerator-saves-from-the-menu-bar)
    - [Open replaces the buffer with the file content](#scenario-open-replaces-the-buffer-with-the-file-content)
  - [The Go to Line dialog](#the-go-to-line-dialog)
    - [Ctrl+G opens the dialog with the focus in its field](#scenario-ctrlg-opens-the-dialog-with-the-focus-in-its-field)
    - [validating moves the caret and closes the dialog](#scenario-validating-moves-the-caret-and-closes-the-dialog)
    - [a line number beyond the end goes to the last line](#scenario-a-line-number-beyond-the-end-goes-to-the-last-line)
    - [Escape cancels and returns the focus where it was, with the caret unchanged](#scenario-escape-cancels-and-returns-the-focus-where-it-was-with-the-caret-unchanged)
  - [Accelerators depend on the focus](#accelerators-depend-on-the-focus)
    - [the Save accelerator does not fire while the dialog has the focus](#scenario-the-save-accelerator-does-not-fire-while-the-dialog-has-the-focus)
    - [the Save accelerator fires again once the dialog is closed](#scenario-the-save-accelerator-fires-again-once-the-dialog-is-closed)
  - [Keyboard navigation in the menu bar](#keyboard-navigation-in-the-menu-bar)
    - [F10 moves the focus to the menu bar, and arrows move between menus](#scenario-f10-moves-the-focus-to-the-menu-bar-and-arrows-move-between-menus)
    - [Down opens the focused menu and moves into its items](#scenario-down-opens-the-focused-menu-and-moves-into-its-items)
- [Traceability](#traceability)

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
| File entry | menuitem | `File`, opening the `File` menu |
| Navigate entry | menuitem | `Navigate`, opening the `Navigate` menu |
| Help entry | menuitem | `Help`, opening the `Help` menu |
| File menu | menu | `File`, the popup, while it is open |
| Navigate menu | menu | `Navigate`, the popup, while it is open |
| Help menu | menu | `Help`, the popup, while it is open |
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

## Behavior

The scenarios chain in document order: the first scenario starts the
application, every scenario then picks up on the same instance, and the
last scenario of the document closes the window. A scenario that needs
a pristine buffer resets it with `New` (`Ctrl+N`) instead of
relaunching.

### Launching the editor

On a fresh application the buffer is empty and not attached to any
file: saving it writes the file `document.txt` in the working
directory. The `Text` field has the focus, and the status bar shows the
file name, then the one-based caret position — `document.txt Ln 1,
Col 1`.

The menu bar is a composite: each of its entries is a `menuitem`
carrying the name of the menu it opens, and pressing such an entry
opens that menu. The menu itself — the popup, of role `menu`, carrying
the same name — exists only while it is open, and is what holds the
items at that moment. Pressing an item triggers its action and closes
the menu. The menu actions are `File`: `New`, `Open...`, `Save`,
`Quit`; `Navigate`: `Go to Line...`; `Help`: `About`. `Quit` closes the
application window. `About` opens a dialog that carries the application
name and closes on its dismissal control or on `Escape`; its content is
otherwise not asserted by any scenario.

#### Scenario: the editor opens on an empty document

- Given there is no file `document.txt`

- When I run `./editor`

- Then a window named `Editor` appears
- And there is a menuitem named `File`
- And there is a menuitem named `Navigate`
- And there is a menuitem named `Help`
- And there is a textbox named `Text`
- And the `Text` textbox is empty
- And the focus is on the `Text` textbox
- And the `Status` status contains `document.txt Ln 1, Col 1`

#### Scenario: the File menu holds its items

The menu popup exists while open; `Escape` closes it and returns the
focus to the entry in the bar.

- Given the focus is on the `Text` textbox
  (left there by the launch scenario)

- When I press the `File` menuitem

- Then the `File` menu contains a `New` menuitem
- And the `File` menu contains an `Open...` menuitem
- And the `File` menu contains a `Save` menuitem
- And the `File` menu contains a `Quit` menuitem
- When I press the key `Escape`
- Then the focus is on the `File` menuitem

#### Scenario: the Navigate menu holds its items, and F1 opens the Help menu

`F1` opens the `Help` menu as if its entry had been pressed: the menu
opens and the focus moves to its first item, `About`.

- Given the focus is on the `File` menuitem
  (left there by the previous scenario)

- When I press the `Navigate` menuitem

- Then the `Navigate` menu contains a `Go to Line...` menuitem
- When I press the key `Escape`
- Then the focus is on the `Navigate` menuitem
- When I press the key `F1`
- Then the focus is on the `About` menuitem
  (F1 opens the Help menu and moves the focus to its first item)
- And the `Help` menu contains an `About` menuitem
- When I press the key `Escape`
- Then the focus is on the `Help` menuitem

### Editing and saving

Typing moves the caret; the word `modified` follows the position from
the first unsaved change until the buffer is saved — saving, opening or
`New` clears it. `New` empties the buffer and detaches it from any
file: saving after `New` writes `document.txt` again. Opening a file
replaces the buffer with the file's content, with the caret at `Ln 1,
Col 1`; the buffer then saves to the file it was loaded from. A dialog
returns the focus to where it was before it opened when it closes.

#### Scenario: typing marks the document modified

- When I type `Hello, world!` into the `Text` textbox
- Then the `Status` status contains `modified`

#### Scenario: Save from the menu writes the buffer and clears the state

- When I press the `File` menuitem
- And I press the `Save` menuitem

- Then the file `document.txt` contains `Hello, world!`
- And the `Status` status does not contain `modified`

#### Scenario: the Ctrl+S accelerator saves from the menu bar

- When I type `Second line` into the `Text` textbox
  (the semantics set does not move the focus: it stays on the `File`
  entry left by the previous scenario, so the accelerator fires from
  the bar)
- And I press the key combination `Ctrl+S`

- Then the file `document.txt` contains `Second line`
- And the `Status` status does not contain `modified`

#### Scenario: Open replaces the buffer with the file content

The dialog was opened from the menu bar, so it returns the focus
there.

- Given the file `other.txt` containing `Loaded content`

- When I press the `File` menuitem
- And I press the `Open...` menuitem

- Then a `Open File` dialog eventually appears
- And the focus is on the `File name` textbox
- When I enter `other.txt` into the `File name` textbox
- Then the `Text` textbox contains `Loaded content`
- And the focus is on the `File` menuitem
  (the dialog opened from the bar and returns the focus there)
- And the `Status` status contains `other.txt Ln 1, Col 1`
- And the `Status` status does not contain `modified`

### The Go to Line dialog

`Go to Line` moves the caret to the start of the requested line: line
`2` in a three-line document shows `Ln 2, Col 1`. A number greater
than the number of lines goes to the last line, not refused. The
dialog validates on `Go` and on `Enter` in the `Line number` field,
and cancels on `Escape` and on `Cancel`, in both cases returning the
focus to where it was before the dialog opened, with the caret where
it was. Inside a dialog, `Enter` in a field validates the dialog (as
its validation button does), and `Escape` cancels it.

#### Scenario: Ctrl+G opens the dialog with the focus in its field

`Ctrl+N` resets the buffer instead of relaunching the editor; the
three typed lines move the caret to `Ln 3, Col 7`.

- Given the focus is on the `File` menuitem
  (left there by the previous scenario)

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
- And the focus is on the `File` menuitem
  (the dialog opened from the bar and returns the focus there)

#### Scenario: a line number beyond the end goes to the last line

- When I press the key combination `Ctrl+G`
- And I enter `99` into the `Line number` textbox

- Then the `Status` status contains `document.txt Ln 3, Col 1`
- And the focus is on the `File` menuitem

#### Scenario: Escape cancels and returns the focus where it was, with the caret unchanged

- When I press the key combination `Ctrl+G`
- And I press the key `Escape`

- Then the focus is on the `File` menuitem
- And the `Status` status contains `document.txt Ln 3, Col 1`

### Accelerators depend on the focus

Five accelerators are bound to the menus: `Ctrl+N` (New), `Ctrl+O`
(Open), `Ctrl+S` (Save) and `Ctrl+G` (Go to Line) fire their `File` or
`Navigate` action, and `F1` opens the `Help` menu. An accelerator fires
when the focus is anywhere in the main window — the text field, the
menu bar — and never fires while a dialog has the focus: a key pressed
inside a dialog is dialog-scoped, and must not trigger a window-scoped
accelerator. `Ctrl+S` while the `Go to Line` dialog has the focus does
nothing: the document stays modified, and nothing is written. This
focus dependence is the main subject matter of this witness.

#### Scenario: the Save accelerator does not fire while the dialog has the focus

The three unsaved lines of the Go to Line theme are the unsaved
content, and erasing the file makes the check below meaningful.

- Given there is no file `document.txt`
- And the focus is on the `File` menuitem
  (left there by the previous scenario; the three unsaved lines of
  the Go to Line theme are the unsaved content, and erasing the
  file makes the check below meaningful)

- When I press the key combination `Ctrl+G`
- And I press the key combination `Ctrl+S`

- Then there is no file `document.txt`
- And the `Status` status contains `modified`
- When I press the key `Escape`
- Then the focus is on the `File` menuitem

#### Scenario: the Save accelerator fires again once the dialog is closed

- When I press the key combination `Ctrl+S`

- Then the file `document.txt` contains `line 1`
- And the file `document.txt` contains `line 3`
- And the `Status` status does not contain `modified`

### Keyboard navigation in the menu bar

| Key | Effect |
|---|---|
| `F10` | moves the focus to the menu bar, that is to its first entry, the `File` menuitem: a menu bar is a composite, whose focus lives on one of its entries, never on the bar itself |
| `Right` / `Left` on a bar entry | move between the entries, wrapping around from `Help` back to `File` and from `File` back to `Help` |
| `Down` on an entry | opens its menu and moves the focus to the menu's first item; `Up` and `Down` then move between the items |
| `Escape` | closes an open menu and returns the focus to the menu's entry in the bar; with no menu open, leaves the focus where it is |

While a menu is open, `Right` and `Left` also switch to the adjacent
menu: the open one closes, the other opens with its first item
focused — the navigation does not require closing a menu first.

#### Scenario: F10 moves the focus to the menu bar, and arrows move between menus

- Given the focus is on the `File` menuitem
  (left there by the previous scenarios)

- When I press the key `F10`
- Then the focus is on the `File` menuitem
- When I press the key `Right`
- Then the focus is on the `Navigate` menuitem
- When I press the key `Right`
- Then the focus is on the `Help` menuitem
- When I press the key `Right`
- Then the focus is on the `File` menuitem
  (wrap-around from Help to File)
- When I press the key `Left`
- Then the focus is on the `Help` menuitem
- When I press the key `Escape`
  (no menu is open: Escape leaves the focus where it is)
- Then the focus is on the `Help` menuitem

#### Scenario: Down opens the focused menu and moves into its items

- Given the focus is on the `Help` menuitem
  (left there by the previous scenario)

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
- Then the focus is on the `Help` menuitem
- Then I close the window

## Traceability

The other way round than the behavior scenarios: one row per capability, as
defined in `docs/gui_features.md` and `docs/proposed/`, naming the
themes that exercise it.

| Capability | Exercised by | Step forms |
|---|---|---|
| G005 launch and window observation | launching | `When I run`, `a window named Editor appears` |
| G015 widget by role and name, and its content | launching, editing and saving, go to line | `there is a menuitem named`, `there is a textbox named`, `the Status status contains` |
| G020 press an action on a control | launching, editing and saving | `I press the <name> menuitem`, `the <name> menu contains` |
| G025 dialog appearance, with bounded waiting | editing and saving (Open), go to line, accelerators | `a <name> dialog eventually appears` |
| G030 text fields and focus | launching, go to line, accelerators, keyboard navigation | `the focus is on the <name> <role>` |
| G035 type text into a field, and enter it | editing and saving, go to line | `I type ... into the <name> textbox`, `I enter ... into the <name> textbox` |
| G060 focus and keyboard navigation | launching, keyboard navigation | `I press the key <key>` |
| G095 close the window | the last scenario | `I close the window` |
| G100 menus, menu bar and menu items (new) | launching, editing and saving, keyboard navigation | `the <name> menu contains a <name> menuitem` |
| G105 accelerators and their focus scoping (new) | launching, editing and saving, go to line, accelerators | `I press the key combination <combo>`, `I press the key F1` |
| file content (CLI grammar) | editing and saving, accelerators | `the file <name> contains`, `the file <name> does not exist` |
