-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2024, Lionel Draghi
-- -----------------------------------------------------------------------------

--  GUI backends root: the runner only sees this package, and dispatches
--  every GUI operation to the Selected backend access, set at startup by
--  whoever owns a concrete backend (a backend executable crate main,
--  cf. docs/dev/design_discussions.md (D16)).
--
--  The core embeds no concrete backend anymore: the default is no
--  backend at all. A document with GUI steps and no registered backend
--  is rejected before the first scenario runs, once the documents are
--  analysed (cf. BBT.Driver), and each operation below raises
--  No_Backend_Available as a late run time fallback.

package BBT.Backends is

   No_Backend_Available : exception;
   --  Raised by every root operation when no backend was registered

   type Backend is abstract tagged null record;
   --  The abstract backend interface; every concrete backend owns its
   --  accessibility environment and the pid correlation with the
   --  launched application

   procedure Launch
     (The_Backend : in out Backend; Binary_Path : String) is abstract;
   --  Spawns the application binary, records its pid as the
   --  correlation target for the accessibility tree walk

   procedure Shutdown (The_Backend : in out Backend) is abstract;
   --  Kills and reaps the last launched application, if any

   function Window_Appears
     (The_Backend : Backend; Expected_Title : String := "")
      return Boolean
     is abstract;
   --  Polls the accessibility bus for a top-level window of the
   --  launched application, within the bounded harness deadline

   function Observed_Title (The_Backend : Backend) return String
     is abstract;
   --  The title of the last window matched by Window_Appears, for
   --  the failure diagnostic

   function Window_Contains
     (The_Backend : Backend; Expected : String) return Boolean
     is abstract;
   --  The rendered text content of the application windows: the
   --  accessible names and Text interface content of the whole
   --  subtree, dialogs included

   function Widget_Named
     (The_Backend : Backend; Role : String; Name : String)
      return Boolean
     is abstract;
   --  A widget of AT-SPI role Role and accessible name Name exists in
   --  the launched application

   function Widget_Enabled
     (The_Backend : Backend; Role : String; Name : String)
      return Boolean
     is abstract;
   --  The user-visible enabled state of the named widget (STATE_
   --  SENSITIVE on GTK 4, which never emits STATE_ENABLED)

   function Widget_Selected
     (The_Backend : Backend; Role : String; Name : String)
      return Boolean
     is abstract;
   --  The user-visible selected state of the named widget (the ARIA
   --  aria-selected of an option, the AT-SPI STATE_SELECTED of a
   --  list row): the item of a choice list that the user has chosen

   function Widget_Checked
     (The_Backend : Backend; Role : String; Name : String)
      return Boolean
     is abstract;
   --  The user-visible checked state of the named widget (the ARIA
   --  aria-checked of a checkbox, the AT-SPI STATE_CHECKED of a toggle
   --  control): the two-state control the user has set

   function Press_Widget
     (The_Backend : Backend; Role : String; Name : String)
      return Boolean
     is abstract;
   --  Semantic activation of the named widget (the first AT-SPI
   --  action, not injected input)

   function Widget_Contains
     (The_Backend : Backend; Role, Name, Expected : String)
      return Boolean
     is abstract;
   --  The rendered text of the named widget subtree contains the
   --  expected text (list content checks, G030)

   function Widget_Is_Empty
     (The_Backend : Backend; Role : String; Name : String)
      return Boolean
     is abstract;
   --  The named container widget holds no item (the item family of
   --  the is empty semantics, G080)

   function Widget_Value_Is_Empty
     (The_Backend : Backend; Role : String; Name : String)
      return Boolean
     is abstract;
   --  The named field widget holds no text: the value's emptiness,
   --  not the structure's (the field family of the is empty
   --  semantics, G080)

   function Widget_Contains_Widget
     (The_Backend : Backend;
      Role        : String;
      Name        : String;
      Inner_Role  : String;
      Inner_Name  : String)
      return Boolean
     is abstract;
   --  The named container widget holds the named widget: the
   --  region-scoped lookup of the composition step ("the `Bass` region
   --  contains the `Volume` slider"), which is what lets two regions
   --  carry controls with the same accessible names

   function Widget_Item_Count
     (The_Backend : Backend; Role : String; Name : String)
      return Natural
   is abstract;
   --  The number of children of the named container widget (the
   --  "`To do` list has `3` items" step, G080)

   function Focused_Widget_Is
     (The_Backend : Backend; Role : String; Name : String)
      return Boolean
     is abstract;
   --  G030: the widget of that role and accessible name is the one
   --  that holds the keyboard focus. Raises No_Backend_Available
   --  where the backend cannot observe the focus.

   procedure Press_Key (The_Backend : in out Backend; Keys : String)
     is abstract;
   --  G060/G105: real keyboard input to the focused widget — a named
   --  key ("Escape", "F10", "Right") or a modifier combination
   --  ("Ctrl+S"). The application reacts the way it reacts to its
   --  user's keys; nothing is asserted here. Raises
   --  No_Backend_Available where the backend cannot inject key events.

   procedure Set_Scope
     (The_Backend : in out Backend; Role : String; Name : String) is null;
   --  Restricts the lookups of the next step to the subtree of the
   --  named container — the "in the `Treble` region" clause of a
   --  widget step, and the only way two regions carrying the same
   --  control names are told apart. A backend that cannot narrow a
   --  lookup keeps the null body: the step then reads the unscoped
   --  widget, which the witness's own scenario makes visible.

   procedure Clear_Scope (The_Backend : in out Backend) is null;
   --  Back to the whole application, after a step

   procedure Type_Into
     (The_Backend : in out Backend;
      Role        : String;
      Name        : String;
      Text        : String)
   is abstract;
   --  Types Text into the named widget: a semantic value set (its
   --  backend equivalent of the ARIA textbox accessible value, AT-SPI:
   --  the EditableText interface), without any validation. The
   --  validation is a separate semantic press (Press_Widget) on an
   --  application action; no injected Enter.

   procedure Enter_Into
     (The_Backend : in out Backend;
      Role        : String;
      Name        : String;
      Text        : String)
   is abstract;
   --  The value set of Type_Into, followed by the field commit (its
   --  Enter key). Raises No_Backend_Available when the named field is
   --  not reachable or the commit cannot be injected.

   procedure Set_Value
     (The_Backend : in out Backend;
      Role        : String;
      Name        : String;
      Value       : String)
   is abstract;
   --  The semantic value set on a named valued widget (a slider, a
   --  spinbutton): the G085 "I set the `name` `role` to `value`"
   --  step. Not an injected drag or key sequence: whatever the
   --  toolkit does when its user moves the control is the toolkit's
   --  own reaction to the value change. Raises No_Backend_Available
   --  when the named widget is not reachable or carries no value.

   function Increment_Widget
     (The_Backend : Backend; Role : String; Name : String)
      return Boolean
   is abstract;
   --  The G090 spinbutton step: one step of the widget's own
   --  arithmetic — its step size on its adjustment — the scenario
   --  stating the intent, the widget owning the value. False when the
   --  named widget is not reachable.

   function Decrement_Widget
     (The_Backend : Backend; Role : String; Name : String)
      return Boolean
   is abstract;
   --  The symmetric decrement, same feature number (G090), symmetric
   --  wording: one step backward.

   function Close_Window
     (The_Backend : Backend; Title : String := "")
      return Boolean
   is abstract;
   --  Closes the window named Title, or the launched application's
   --  only window when no title is given, through the accessibility
   --  close action where the stack provides one (window.close on
   --  GTK 4): a graceful close, the application's own close path,
   --  with a process-level close as the backend fallback. The
   --  application process is reaped when it ends with its windows.

   Selected : access Backend'Class := null;
   --  Set at startup by whoever owns a concrete backend; left null
   --  when bbt runs backend-less

   procedure Launch (Binary_Path : String);
   --  Dispatches to Selected.Launch, or raises the above exception

   procedure Shutdown;
   --  Dispatches to Selected.Shutdown, no-op without backend

   function Window_Appears (Expected_Title : String := "") return Boolean;
   --  Dispatches to Selected.Window_Appears, False without backend

   function Observed_Title return String;
   --  Dispatches to Selected.Observed_Title, "" without backend

   function Window_Contains (Expected : String) return Boolean;
   --  Dispatches to Selected.Window_Contains, False without backend

   function Widget_Named (Role : String; Name : String) return Boolean;
   --  Dispatches to Selected.Widget_Named, False without backend

   function Widget_Enabled
     (Role : String; Name : String) return Boolean;
   --  Dispatches to Selected.Widget_Enabled, False without backend

   function Widget_Selected
     (Role : String; Name : String) return Boolean;
   --  Dispatches to Selected.Widget_Selected, False without backend

   function Widget_Checked
     (Role : String; Name : String) return Boolean;
   --  Dispatches to Selected.Widget_Checked, False without backend

   function Press_Widget (Role : String; Name : String) return Boolean;
   --  Dispatches to Selected.Press_Widget, False without backend

   function Focused_Widget_Is (Role : String; Name : String) return Boolean;
   --  Dispatches to Selected.Focused_Widget_Is, False without backend

   procedure Press_Key (Keys : String);
   --  Dispatches to Selected.Press_Key, raises No_Backend_Available
   --  without backend

   function Widget_Contains
     (Role, Name, Expected : String) return Boolean;
   --  Dispatches to Selected.Widget_Contains, False without backend

   function Widget_Is_Empty (Role : String; Name : String) return Boolean;
   --  The is empty semantics, per role family (G080's decided one):
   --  no text for the field family, dispatched to
   --  Selected.Widget_Value_Is_Empty; no item for the list family,
   --  dispatched to Selected.Widget_Is_Empty; a (qualifier, role)
   --  pair that means nothing raises No_Backend_Available instead of
   --  answering. False without backend

   function Widget_Contains_Widget
     (Role, Name, Inner_Role, Inner_Name : String) return Boolean;
   --  Dispatches to Selected.Widget_Contains_Widget, False without
   --  backend

   function Widget_Item_Count
     (Role : String; Name : String) return Natural;
   --  Dispatches to Selected.Widget_Item_Count, 0 without backend

   procedure Set_Scope (Role : String; Name : String);
   --  Dispatches to Selected.Set_Scope, nothing without backend

   procedure Clear_Scope;
   --  Dispatches to Selected.Clear_Scope, nothing without backend

   function Type_Into
     (Role : String; Name : String; Text : String) return Boolean;
   --  Dispatches to Selected.Type_Into, False without backend

   function Enter_Into
     (Role : String; Name : String; Text : String) return Boolean;
   --  Dispatches to Selected.Enter_Into, False without backend

   procedure Set_Value
     (Role : String; Name : String; Value : String);
   --  Dispatches to Selected.Set_Value, raises No_Backend_Available
   --  without backend

   function Increment_Widget
     (Role : String; Name : String) return Boolean;
   --  Dispatches to Selected.Increment_Widget, False without backend

   function Decrement_Widget
     (Role : String; Name : String) return Boolean;
   --  Dispatches to Selected.Decrement_Widget, False without backend

   function Close_Window (Title : String := "") return Boolean;
   --  Dispatches to Selected.Close_Window, False without backend

end BBT.Backends;
