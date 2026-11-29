# ToDoMVC — the filters as a choice list, and a status bar <!-- omit from toc -->

Source: discussion with the project owner (2026), on the ToDoMVC
witness
Status: absorbed by the staged ToDoMVC refonte (57bcdc8) — the Show
list and the status bar are in the shipped witnesses
Milestone: 1 — minimal loop (Web): both requirements are layout and
naming, they need no new vocabulary

## Need

Two requirements on the ToDoMVC witness, both visible to a user and
neither addressable as it stands:

- the three filters are three separate toggle buttons (`All`,
  `Active`, `Completed`), so a scenario can reach them one at a time
  but cannot see them as the single choice they are — nothing says
  "this is the filter set, exactly one of them is the active one";
- the active counter sits inside the footer, between the mark-all and
  clear-completed controls, in every implementation, and the adi2 one
  puts it there too: a status read in the middle of a button row is
  not where a user looks for it, and the position carries no meaning.

## The two requirements

1. The three filters are **one choice list named `Show`**, whose items
   are `All`, `Active` and `Completed`, instead of three toggle
   buttons. The list sits where the filters sit today.
2. The **status** — the active counter (`0 items left`, `1 item
   left`, `2 items left`) — is in a **status bar at the very bottom of
   the window**, below the footer, spanning the window width, and no
   longer between the two footer buttons.

## Naming: `Show`, not `Shows`

`Show` is the accessible name of the list, i.e. a label naming what the
list controls — the parameter the choice sets (`Show: All | Active |
Completed`). `Shows` is the third-person form of the verb, which needs
a subject and reads as a sentence: a name is not a sentence, and no
other name in the contract is conjugated (`New task`, `To do`, `Done`,
`Clear completed`). The `-s` of `Shows` would also be the only plural
marker among widgets that are all singular or uncountable.

## The specification changes

In `Apps/ToDoMVC/ToDoMVC.md`:

**Widget naming contract** — one row replaces another:

| Before | After |
|---|---|
| `Filters` — toggle button — `All`, `Active`, `Completed` | `Filters` — list — `Show`, its items `All`, `Active`, `Completed` |

The row keeps its place in the table, and the contract gains the
sentence the lists already have: the `Show` list stays exposed whatever
the filter, and exactly one of its items is the active one.

**Layout** — the header (creation line, then the `Show` list) keeps its
place at the top; the footer (mark-all, purge) keeps its place at the
bottom; the status bar is a row of its own, under the footer, the last
thing in the window. It is hidden with the footer when there is no
todo, so a fresh app still shows neither (`the window does not contain
"items left"`), and it holds nothing but the counter text.

**Routing** — the filters section says "the filter buttons are
toggles: the selected one shows the checked aspect" today: it becomes
"one item of the `Show` list is active, and the list shows which —
the item's own selected aspect", with the same behaviour around it
(the active filter survives a restart, an item that no longer matches
the active filter leaves the list).

**Counter** — unchanged in wording, with its home stated: the status
bar.

## Executable scenarios

Both requirements are assertable with the absorbed vocabulary: a list
is a role + a name (G080), its items have text, and the status bar is
in the window's text. `bbt explain` reads every step below.

```bbt
### Scenario: the filter set is one named list

- Given there is no file `todos.state`
- When I run `./todomvc`
- And I type `Buy milk` into the `New task` textbox
- Then there is a list named `Show`
- And the `Show` list has `3` items
- And the `Show` list contains `All`
- And the `Show` list contains `Active`
- And the `Show` list contains `Completed`

### Scenario: the status bar shows the counter

- Then the window contains `1 item left`
- When I press the `Create` button
- Then the window contains `2 items left`
```

The *active* item of the list is another matter: asserting that `All`
is the active choice needs the selected state, which
[G045](G045_widget_states.md) proposes and no backend exposes yet. That
scenario joins the suite when G045 is absorbed, with the same steps
plus `the `All` listitem is selected`. Until then, the stories assert
the list, its item count and its contents, never the active choice.

## Consequences per implementation

- **gtk4** (`Apps/ToDoMVC/gtk4`): the filter box becomes a `GtkListBox`
  in single-selection mode, accessible name `Show`, one row per filter
  and the row's own text as the item name; the counter label leaves the
  footer box for a status row appended last to the window's main box.
- **web** (`Apps/ToDoMVC/web`): the three `aria-pressed` buttons become
  a list exposing `role=list` with three `role=listitem` children
  carrying `aria-selected`, so the vocabulary reaches them; the counter
  span moves from the footer to a status row at the bottom of the page.
- **adi2** (`Apps/ToDoMVC/adi2`): the three switch-backed buttons
  become a `Label_List` — the widget the two todo lists already use,
  whose rows are named by their text and whose selection state the
  bridge serializes. That removes the deviation the README documents
  ("the filters are buttons, not toggle buttons: Adi2's switch widget
  carries neither a name nor a size"), so **the README's deviation list
  shrinks by one item**, and the footer loses the counter to a status
  row added after it.

In all three, the status bar is a container of its own: a horizontal
box holding a single label, appended last.

## Non-goals

- No new vocabulary entry: the list and its items are G080's, the
  placement is layout. The `status` role of
  [G040](G040_alert_status.md) would name the bar semantically later;
  this requirement only moves the text and gives it a home.
- No keyboard navigation requirement (arrows in the list, Tab into it):
  that is [G060](G060_focus_navigation.md).
- No change to the filter *semantics* (which todos each filter shows)
  nor to the persisted `F <filter>` line of the storage.

## Acceptance criteria

- The three implementations expose a list named `Show` with exactly
  three items, `All`, `Active` and `Completed`, in that order.
- The counter appears in a row below the footer, spanning the window,
  in the three implementations; no implementation shows it between two
  buttons any more.
- The status bar disappears with the footer when there is no todo.
- The stories above pass on every backend, and the two existing
  stories that assert the window text (`2 items left`, the fresh app
  showing no `items left`) still pass unchanged.
- The capability matrix row of the filter step names the list, and the
  adi2 README loses its filter deviation.

## Open questions

- The role: settled — the vocabulary now carries `listbox` and
  `option` (the pair [G050](G050_mvp_widget_roles.md) proposed), and
  the selected state of [G045](G045_widget_states.md) is implemented,
  so the filter list is a `listbox` named `Show` whose items are
  `option`s, one of them selected. A backend projects the pair on the
  roles its toolkit actually reports (GTK 4 reports a `GtkListBox`
  under the *list* role, Adi2 under its list box family), and the
  choice list is told from a plain list by its items' selected state,
  not by a distinct role.
- Should the status bar carry more than the counter later (a saved
  message, an error), or stay the counter's own home?
