-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-- -----------------------------------------------------------------------------
--  GTK 4 implementation of the ToDoMVC witness app (cf. the behavior
--  spec in Apps/ToDoMVC/ToDoMVC.md), symmetric to the Adi2 and web
--  ones (../adi2/src/todomvc.adb, ../web/src/todomvc.adb): same model,
--  same widget naming contract, same storage format, driven over the
--  AT-SPI accessibility bus instead of Adi2's bridge or a browser.
--
--  Gtk.Main.Init first, an explicit window presentation, and the event
--  loop pumped with Main_Context_Iteration.
--
--  Widget naming contract (cf. the spec's widget table): the visible
--  text and the accessible name are the same, and both are set
--  explicitly, so that scenarios resolve every control by role +
--  accessible name, independently from the GTK name propagation
--  defaults. The new todo input is the exception: its accessible name
--  is "New task" (a subject, like every other widget), and its
--  placeholder text "What needs to be done?" is a visual hint only.
--
--    textbox   "New task"                    new todo input (placeholder:
--                                            "What needs to be done?")
--    button    "Create"                      todo creation (single)
--    checkbox  "Show Done List"              the Done zone display, a
--                                            two-state control carrying
--                                            its checked state (G045),
--                                            checked on a fresh app
--    list      "To do"                       todos still to be done (G080)
--    list      "Done"                        completed todos (G080)
--    button    "Complete"                    completion toggle, on the
--                                            selected todo
--    button    "Edit"                        edition trigger, on the
--                                            selected todo
--    button    "Delete"                      delete control, on the
--                                            selected todo
--    textbox   "Edit todo"                   edition input of the row
--                                            being edited
--    button    "Forget"                      completed purge, under the
--                                            Done list
--    label     "N items left" / "1 item left" active counter (status bar,
--                                            the last row of the window)
--
--  Layout, as the spec draws it: one window of three horizontal bands —
--  the header (creation line then the Show Done List control), the body
--  (the To do zone on the left with Complete, Edit and Delete under its
--  list, the Done zone on the right with Forget under its list), and
--  the status bar as the last row of the window, spanning its width and
--  carrying the "N items left" counter. The zones are frames carrying
--  their list's own name as a title; unchecking Show Done List takes the
--  Done zone away as a whole — title, list, frame and the Forget
--  control — and leaves the To do zone the whole width.
--
--  The actions a press step reaches: the entries expose their commit
--  as a `submit` action (in the group of the box that holds them —
--  the GTK 4 bridge merges widget action groups into boxes, not into
--  entries), and the buttons do their work on their own ::activate,
--  because a GTK 4 button defers ::clicked to a 250 ms timeout a
--  state change can cancel: the work runs immediately, and the
--  deferred ::clicked is recognized by the stamp and skipped. A
--  mouse click, which emits ::clicked alone, is never skipped.
--
--  Selection: activating a todo's title selects it, in either list; the
--  selected todo is highlighted, and the unique "Edit", "Delete" and
--  "Complete" buttons apply to it, insensitive while the selection is
--  empty. "Forget" is insensitive while no todo is completed.
--
--  Persistence: 'todos.state' in the current directory, with one
--  'U <title>' (undone) or 'D <title>' (done) line per todo, plus a
--  'S on'/'S off' line for the Show Done List state (the same format as
--  the Adi2 and web implementations). It is written on every model
--  change, so that closing the window never loses an acknowledged
--  change; an edition in progress is never persisted (per spec, a
--  restart discards it).
--
--  Note on editing: the reference app edits on double click and cancels
--  with Escape; the semantic vocabulary has no key events nor double
--  clicks, so the spec's equivalent explicit controls are used instead.
--  Validating the "Edit todo" field and leaving it both commit the
--  edition, as does selecting another todo; pressing "Edit" again while
--  the edition is open cancels it, the previous title untouched.
-- -----------------------------------------------------------------------------

with Ada.Calendar;
with Ada.Directories;with Ada.Strings;                --  used by Trimmed
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Interfaces.C;
with Interfaces.C.Strings;
with System;

with Glib;
with Glib.Main;
with Glib.Object;
with Glib.Simple_Action;
with Glib.Simple_Action_Group;
with Glib.Variant;

with Gdk.Display;
with Gtk.Box;
with Gtk.Button;
with Gtk.Check_Button;
with Gtk.Css_Provider;
with Gtk.Enums;
with Gtk.Event_Controller_Focus;
with Gtk.Frame;
with Gtk.GEntry;
with Gtk.Label;
with Gtk.List_Box;
with Gtk.List_Box_Row;
with Gtk.Main;
with Gtk.Style_Context;
with Gtk.Widget;
with Gtk.Window;

procedure TodoMvc is

   package SU renames Ada.Strings.Unbounded;
   use Gtk.Enums;
   use type Ada.Calendar.Time;

   --  The row widgets are reached through access values: testing them
   --  against null needs the operators of their own types in view
   use type Gtk.Label.Gtk_Label;
   use type Gtk.GEntry.Gtk_Entry;
   use type Gtk.List_Box_Row.Gtk_List_Box_Row;
   use type Glib.Simple_Action.Gsimple_Action;

   --  Model ------------------------------------------------------------------

   Max_Todos : constant := 100;

   type Todo_Array is array (1 .. Max_Todos) of SU.Unbounded_String;
   type Done_Array is array (1 .. Max_Todos) of Boolean;

   Todos : Todo_Array;
   Done  : Done_Array;
   Last  : Natural := 0;
   --  The todos in creation order, done ones included. No todo is ever
   --  filtered out: a done todo sits in the Done list, an undone one in
   --  the To do list.

   Selected : Natural := 0;
   --  The todo selected by activating its title, 0 when none: the
   --  unique Complete, Edit and Delete controls are insensitive then

   Editing : Natural := 0;
   --  The todo whose edition is open, 0 when none. While an edition is
   --  open, Editing = Selected: the edition only starts on the selected
   --  todo, and selecting another one commits it first.

   Show_Done : Boolean := True;
   --  Whether the Done zone is displayed, i.e. the state of the Show
   --  Done List control

   State_File_Name : constant String := "todos.state";

   --  View -------------------------------------------------------------------

   Win           : Gtk.Window.Gtk_Window;
   Root_Box      : Gtk.Box.Gtk_Box;

   Header_Box    : Gtk.Box.Gtk_Box;
   New_Todo      : Gtk.GEntry.Gtk_Entry;
   Create_Button : Gtk.Button.Gtk_Button;
   Show_Check    : Gtk.Check_Button.Gtk_Check_Button;
   Show_Toggle_Action : Glib.Simple_Action.Gsimple_Action;
   --  The toggle action the Show Done List control exposes over AT-SPI

   New_Submit_Action : Glib.Simple_Action.Gsimple_Action;
   Edit_Submit_Action : Glib.Simple_Action.Gsimple_Action;
   --  The commit of each entry, exposed as an action of its own: the
   --  enter step's carrier over AT-SPI (cf. On_New_Submit and
   --  On_Edit_Submit)

   Body_Box      : Gtk.Box.Gtk_Box;

   Todo_Zone     : Gtk.Frame.Gtk_Frame;
   Todo_Box      : Gtk.Box.Gtk_Box;
   Todo_List     : Gtk.List_Box.Gtk_List_Box;
   Todo_Actions  : Gtk.Box.Gtk_Box;
   Complete_Button : Gtk.Button.Gtk_Button;
   Edit_Button     : Gtk.Button.Gtk_Button;
   Delete_Button   : Gtk.Button.Gtk_Button;

   Done_Zone     : Gtk.Frame.Gtk_Frame;
   Done_Box      : Gtk.Box.Gtk_Box;
   Done_List     : Gtk.List_Box.Gtk_List_Box;
   Done_Actions  : Gtk.Box.Gtk_Box;
   Forget_Button : Gtk.Button.Gtk_Button;

   Status_Bar    : Gtk.Box.Gtk_Box;
   Counter_Label : Gtk.Label.Gtk_Label;

   Css_Provider  : Gtk.Css_Provider.Gtk_Css_Provider;

   type Row_Array is array (1 .. Max_Todos)
     of Gtk.List_Box_Row.Gtk_List_Box_Row;
   type Label_Array is array (1 .. Max_Todos) of Gtk.Label.Gtk_Label;
   type Entry_Array is array (1 .. Max_Todos) of Gtk.GEntry.Gtk_Entry;
   type Action_Array is array (1 .. Max_Todos)
     of Glib.Simple_Action.Gsimple_Action;

   Rows        : Row_Array := [others => null];
   Row_Labels  : Label_Array := [others => null];
   Row_Editors : Entry_Array := [others => null];
   --  The widgets of each row, by position in the model. A row is
   --  created once, then reused: a model change creates, moves or takes
   --  a row away, and updates the rows the model still holds in place.
   --  No widget a scenario may be acting on is destroyed behind its
   --  back.

   Row_Pool_Created : Natural := 0;
   --  How many rows exist: the rows of position 1 .. Row_Pool_Created

   Actions_For_Todos : Action_Array := [others => null];
   --  The select action of each row, resolved back to a todo index by
   --  the handler (cf. On_Select_Action)

   Deleted_By_Commit : Natural := 0;
   --  The todo the last edition commit destroyed, 0 when none: a
   --  caller holding an index after it shifts by one

   Guard : Boolean := False;
   --  True while the view reflects a programmatic change: the signals
   --  of synchronized widgets do not trigger new model changes, and an
   --  editor destroyed by a rebuild does not commit

   Quit_Requested : Boolean := False;

   --  Forward declarations ---------------------------------------------------

   procedure Update_State;
   procedure Update_Rows;
   procedure Refresh;
   procedure Save_Todos;
   procedure Load_Todos;
   procedure Ensure_Row (Index : Positive);
   procedure Place_Row (Index : Positive);
   procedure Detach_Row (Index : Positive);

   --  Helpers ----------------------------------------------------------------

   function Trimmed (Text : String) return String is
     (Ada.Strings.Fixed.Trim (Text, Ada.Strings.Both));

   function Img (Index : Natural) return String is
     (Ada.Strings.Fixed.Trim (Natural'Image (Index), Ada.Strings.Left));

   function Title_Of (Index : Natural) return String is
     (SU.To_String (Todos (Index)));

   function Is_Done (Index : Natural) return Boolean is
     (Index in 1 .. Last and then Done (Index));

   procedure Focus (Wg : not null access Gtk.Widget.Gtk_Widget_Record'Class) is
      Ignored : Boolean;
   begin
      Ignored := Wg.Grab_Focus;
      pragma Unreferenced (Ignored);
   end Focus;

   --  The todo index travels in the row's widget name ("row:5") and is
   --  parsed back by the handlers: the actions are rebuilt with the
   --  rows, and thunks are not available here.

   function Index_Of (Named : String) return Natural is
      Col : Natural := 0;
   begin
      for I in reverse Named'Range loop
         if Named (I) = ':' then
            Col := I;
            exit;
         end if;
      end loop;
      if Col = 0 or else Col = Named'Last then
         return 0;
      end if;
      return Natural'Value (Named (Col + 1 .. Named'Last));
   exception
      when Constraint_Error => return 0;
   end Index_Of;

   --  Accessible names -------------------------------------------------------
   --  GTK 4 does not propagate a widget's visible text as the accessible
   --  name of every control (notably entries), so the naming contract is
   --  set explicitly, with gtk_accessible_update_property. That C
   --  function is variadic; GNAT accepts to import it with its fixed
   --  prefix: the string value, then the -1 list terminator.

   procedure Set_Accessible_Name
     (Wg   : not null access Gtk.Widget.Gtk_Widget_Record'Class;
      Name : String)
   is
      Prop_Label : constant Interfaces.C.int := 4;
      --  GTK_ACCESSIBLE_PROPERTY_LABEL (enum order checked in the
      --  GtkAda binding and in gtkaccessible.h).

      procedure G_Accessible_Update_Property
        (Self     : System.Address;
         Property : Interfaces.C.int;
         Text     : Interfaces.C.Strings.chars_ptr;
         List_End : Interfaces.C.int);
      pragma Import (C, G_Accessible_Update_Property,
                        "gtk_accessible_update_property");

      C_Name : Interfaces.C.Strings.chars_ptr
        := Interfaces.C.Strings.New_String (Name);
   begin
      G_Accessible_Update_Property
        (Glib.Object.Get_Object (Wg.all'Access),
         Prop_Label,
         C_Name,
         Interfaces.C.int (-1));
      Interfaces.C.Strings.Free (C_Name);
   end Set_Accessible_Name;

   --  State queries ----------------------------------------------------------

   function Active_Count return Natural is
      N : Natural := 0;
   begin
      for I in 1 .. Last loop
         if not Done (I) then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Active_Count;

   function Any_Done return Boolean is
     (for some I in 1 .. Last => Done (I));

   function Counter_Text return String is
      N : constant Natural := Active_Count;
   begin
      return Img (N) & (if N = 1 then " item left" else " items left");
   end Counter_Text;

   function Duplicate
     (Title : String; Ignored : Natural := 0) return Boolean;
   --  Whether another todo than Ignored carries Title, Ignored = 0
   --  meaning none is set aside

   function Duplicate
     (Title : String; Ignored : Natural := 0) return Boolean
   is
      Text : constant String := Trimmed (Title);
   begin
      for I in 1 .. Last loop
         if I /= Ignored and then Title_Of (I) = Text then
            return True;
         end if;
      end loop;
      return False;
   end Duplicate;

   --  Model commands ---------------------------------------------------------
   --  They never touch the view nor the storage: the handlers call
   --  Changed (or Save_Todos) once their command is applied.

   function Add (Title : String) return Boolean is
      Text : constant String := Trimmed (Title);
   begin
      if Text'Length = 0 or else Last = Max_Todos
        or else Duplicate (Text)
      then
         --  Empty text and a duplicate are refused alike
         return False;
      end if;
      Last        := Last + 1;
      Todos (Last) := SU.To_Unbounded_String (Text);
      Done (Last)  := False;
      return True;
   end Add;

   procedure Delete (Index : Natural) is
   begin
      if Index in 1 .. Last then
         for J in Index .. Last - 1 loop
            Todos (J) := Todos (J + 1);
            Done (J)  := Done (J + 1);
         end loop;
         Last := Last - 1;
      end if;
   end Delete;

   procedure Toggle (Index : Natural) is
   begin
      if Index in 1 .. Last then
         Done (Index) := not Done (Index);
      end if;
   end Toggle;

   procedure Clear_Completed is
   begin
      for I in reverse 1 .. Last loop
         if Done (I) then
            Delete (I);
         end if;
      end loop;
   end Clear_Completed;

   function Delete_And_Succeed (Index : Natural) return Natural is
      Was_Done : constant Boolean := Is_Done (Index);
   begin
      if Index not in 1 .. Last then
         return 0;
      end if;
      Delete (Index);
      --  The freed slot holds what followed the deleted todo, and the
      --  selection only moves to a todo of the same list: it clears
      --  when nothing of that list follows
      if Index <= Last and then Done (Index) = Was_Done then
         return Index;
      end if;
      return 0;
   end Delete_And_Succeed;

   --  Row updates ------------------------------------------------------------
   --  The label, the accessible name and the editor visibility of one
   --  row, without rebuilding it: a rename, a selection or an edition
   --  leaves the row a scenario is acting on alive.

   procedure Set_Editing_Rendering (Index : Natural; Open : Boolean) is
   begin
      if Index in 1 .. Last then
         if Row_Labels (Index) /= null then
            Row_Labels (Index).Set_Visible (not Open);
         end if;
         if Row_Editors (Index) /= null then
            Row_Editors (Index).Set_Visible (Open);
         end if;
      end if;
   end Set_Editing_Rendering;

   --  Edition ----------------------------------------------------------------

   procedure Commit_Edition is
      Idx  : constant Natural := Editing;
      Text : constant String :=
               (if Idx in 1 .. Last and then Row_Editors (Idx) /= null
                then Trimmed (Row_Editors (Idx).Get_Text)
                else "");
   begin
      Deleted_By_Commit := 0;
      if Idx = 0 then
         return;
      end if;
      --  The edition closes first: nothing of an edition is persisted,
      --  and the model update below must not be read back as one still
      --  in progress
      Editing := 0;
      if Idx not in 1 .. Last then
         return;
      end if;

      if Text'Length = 0 then
         --  Committed empty: the todo goes, and its row with it
         Delete (Idx);
         Deleted_By_Commit := Idx;
         Selected := 0;
         Refresh;                 --  the list holds one row less
      else
         if Text /= Title_Of (Idx) and then not Duplicate (Text, Ignored => Idx)
         then
            Todos (Idx) := SU.To_Unbounded_String (Text);
            Save_Todos;
         end if;
         --  A duplicate is refused and the previous title stays: either
         --  way the row keeps its place, the label comes back with the
         --  title the model holds, and the editor goes away
         Set_Editing_Rendering (Idx, False);
         Ensure_Row (Idx);
         Update_State;
      end if;
   end Commit_Edition;

   --  Selection --------------------------------------------------------------

   procedure Select_Todo (Index : Natural);
   --  Defined with the other handlers, once Commit_Edition is known

   procedure Cancel_Edition is
   begin
      if Editing /= 0 then
         --  The model was never touched during the edition: hiding the
         --  editor restores the previous title untouched
         Set_Editing_Rendering (Editing, False);
         Editing := 0;
         Update_State;
      end if;
   end Cancel_Edition;

   procedure Start_Edition (Index : Natural) is
   begin
      if Index not in 1 .. Last then
         return;
      end if;
      Editing := Index;
      if Row_Editors (Index) /= null then
         Row_Editors (Index).Set_Text (Title_Of (Index));
      end if;
      Set_Editing_Rendering (Index, True);
      if Row_Editors (Index) /= null then
         Focus (Row_Editors (Index));
      end if;
   end Start_Edition;

   --  Handlers ---------------------------------------------------------------

   procedure Changed is
   begin
      Save_Todos;
      Refresh;
   end Changed;

   procedure On_Row_Activated
     (Self : access Gtk.List_Box.Gtk_List_Box_Record'Class;
      Row  : not null access Gtk.List_Box_Row.Gtk_List_Box_Row_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      if not Guard then
         --  A real click on a todo title, and the keyboard equivalent:
         --  selecting the todo
         Select_Todo (Index_Of (Row.Get_Name));
      end if;
   end On_Row_Activated;

   procedure On_Select_Action
     (Action    : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Parameter);
   begin
      if not Guard then
         --  The select action of a row (the AT-SPI action of a test
         --  pressing the todo title): selecting the todo, exactly like
         --  a click on it
         for I in 1 .. Last loop
            if Actions_For_Todos (I)
                 = Glib.Simple_Action.Gsimple_Action (Action)
            then
               Select_Todo (I);
               return;
            end if;
         end loop;
      end if;
   end On_Select_Action;

   procedure On_Edit_Activate
     (Self : access Gtk.GEntry.Gtk_Entry_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      --  Validating the edit input commits the edition
      Commit_Edition;
   end On_Edit_Activate;

   procedure On_Edit_Submit
     (Action    : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Action, Parameter);
   begin
      if not Guard then
         --  The submit action of the Edit todo field, the commit the
         --  enter step activates over AT-SPI: the edition commits,
         --  exactly like the field's own Return handling
         Commit_Edition;
      end if;
   end On_Edit_Submit;

   procedure On_Edit_Focus_Out
     (Self : access Gtk.Event_Controller_Focus.
                     Gtk_Event_Controller_Focus_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      if not Guard then
         --  Leaving the edit input commits the edition
         Commit_Edition;
      end if;
   end On_Edit_Focus_Out;

   procedure Handle_New_Todo is
      Title : constant String := Trimmed (New_Todo.Get_Text);
   begin
      if Editing /= 0 then
         --  The creation line takes the focus away from an open
         --  edition: it commits first, like the blur of a real user
         Commit_Edition;
      end if;
      if Add (Title) then
         New_Todo.Set_Text ("");
         --  The rows are rebuilt, the creation line is not: it keeps
         --  its focus, an added todo does not move the user's cursor
      end if;
      --  Empty text and a duplicate are refused alike: nothing is
      --  appended, and the field keeps what the user typed
      Changed;
   end Handle_New_Todo;

   procedure On_New_Todo_Activate
     (Self : access Gtk.GEntry.Gtk_Entry_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      if not Guard then
         Handle_New_Todo;
      end if;
   end On_New_Todo_Activate;

   --  Button activation ------------------------------------------------------
   --  The a11y activation of a GTK 4 button (what a press step does,
   --  and what the Enter/Space keys do) emits ::activate, and ::clicked
   --  only through a 250 ms timeout (gtk_real_button_activate) that a
   --  state change on the button can cancel before it fires: on the
   --  press path, the work therefore runs on ::activate, immediately.
   --  The deferred ::clicked, when it does arrive, recognizes the
   --  stamp and skips. A mouse click emits ::clicked alone, without a
   --  stamp, and is never skipped.

   type Button_Id is (Btn_Create, Btn_Complete, Btn_Edit, Btn_Delete,
                      Btn_Forget);
   type Stamp_Array is array (Button_Id) of Ada.Calendar.Time;
   Last_Activation : Stamp_Array :=
     [others => Ada.Calendar.Time_Of (Year  => 1901, Month => 1, Day => 1)];

   procedure Stamp_Activation (B : Button_Id) is
   begin
      Last_Activation (B) := Ada.Calendar.Clock;
   end Stamp_Activation;

   function Follows_Activation (B : Button_Id) return Boolean is
      (Ada.Calendar.Clock - Last_Activation (B) <= 0.5);

   procedure On_Create_Activate
     (Self : access Gtk.Button.Gtk_Button_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      Stamp_Activation (Btn_Create);
      if not Guard then
         Handle_New_Todo;
      end if;
   end On_Create_Activate;

   procedure On_Create_Clicked
     (Self : access Gtk.Button.Gtk_Button_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      if Follows_Activation (Btn_Create) then
         return;
      end if;
      if not Guard then
         Handle_New_Todo;
      end if;
   end On_Create_Clicked;

   procedure On_New_Submit
     (Action    : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Action, Parameter);
   begin
      if not Guard then
         --  The submit action of the New task field, the commit the
         --  enter step activates over AT-SPI: the creation line runs,
         --  exactly like the field's own Return handling. The keyboard
         --  synthesis the backend would otherwise fall back on is
         --  unreliable on a Wayland desktop, where it reaches the
         --  compositor's focused window instead of this one.
         Handle_New_Todo;
      end if;
   end On_New_Submit;

   procedure Complete_Selected
   is
   begin
      if Guard or else Selected not in 1 .. Last then
         return;
      end if;
      if Editing /= 0 then
         Commit_Edition;
      end if;
      if Selected in 1 .. Last then
         --  The completion toggle applies to the selected todo, done or
         --  not: pressing it again uncompletes it
         Toggle (Selected);
         --  A todo that moves into a collapsed Done zone leaves the
         --  eye, and with it the controls that apply to it
         if not Show_Done and then Done (Selected) then
            Selected := 0;
         end if;
         Changed;
      end if;
   end Complete_Selected;

   procedure On_Complete_Activate
     (Self : access Gtk.Button.Gtk_Button_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      Stamp_Activation (Btn_Complete);
      Complete_Selected;
   end On_Complete_Activate;

   procedure On_Complete_Clicked
     (Self : access Gtk.Button.Gtk_Button_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      if Follows_Activation (Btn_Complete) then
         return;
      end if;
      Complete_Selected;
   end On_Complete_Clicked;

   procedure Edit_Selected (Idx : Natural);
   --  The Edit button's work: open the edition of the selected todo,
   --  or cancel the one already open

   procedure Edit_Selected (Idx : Natural) is
   begin
      if Guard then
         return;
      end if;
      if Editing /= 0 then
         --  Second press while an edition is open: cancel it, the
         --  previous title is restored untouched
         Cancel_Edition;
      elsif Idx in 1 .. Last then
         Start_Edition (Idx);
      end if;
   end Edit_Selected;

   procedure On_Edit_Button_Activate
     (Self : access Gtk.Button.Gtk_Button_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      Stamp_Activation (Btn_Edit);
      Edit_Selected (Selected);
   end On_Edit_Button_Activate;

   procedure On_Edit_Clicked
     (Self : access Gtk.Button.Gtk_Button_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      if Follows_Activation (Btn_Edit) then
         return;
      end if;
      Edit_Selected (Selected);
   end On_Edit_Clicked;

   procedure Delete_Selected
   is
   begin
      if Guard or else Selected not in 1 .. Last then
         return;
      end if;
      if Editing /= 0 then
         Commit_Edition;
      end if;
      if Selected in 1 .. Last then
         Selected := Delete_And_Succeed (Selected);
         Changed;
      end if;
   end Delete_Selected;

   procedure On_Delete_Activate
     (Self : access Gtk.Button.Gtk_Button_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      Stamp_Activation (Btn_Delete);
      Delete_Selected;
   end On_Delete_Activate;

   procedure On_Delete_Clicked
     (Self : access Gtk.Button.Gtk_Button_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      if Follows_Activation (Btn_Delete) then
         return;
      end if;
      Delete_Selected;
   end On_Delete_Clicked;

   procedure Forget_Selected
   is
   begin
      if Guard then
         return;
      end if;
      if Editing /= 0 then
         Commit_Edition;
      end if;
      --  The done todos go for good, storage included
      Clear_Completed;
      if Selected > Last or else Is_Done (Selected) then
         Selected := 0;
      end if;
      Changed;
   end Forget_Selected;

   procedure On_Forget_Activate
     (Self : access Gtk.Button.Gtk_Button_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      Stamp_Activation (Btn_Forget);
      Forget_Selected;
   end On_Forget_Activate;

   procedure On_Forget_Clicked
     (Self : access Gtk.Button.Gtk_Button_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      if Follows_Activation (Btn_Forget) then
         return;
      end if;
      Forget_Selected;
   end On_Forget_Clicked;

   procedure On_Show_Toggled
     (Self : access Gtk.Check_Button.Gtk_Check_Button_Record'Class)
   is
      Shown : constant Boolean := Self.Get_Active;
   begin
      if Guard or else Shown = Show_Done then
         return;
      end if;
      if Editing /= 0 then
         Commit_Edition;
      end if;
      --  Unchecking clears a selection held by the Done zone before
      --  collapsing it: the controls never apply to an invisible todo
      if not Shown and then Is_Done (Selected) then
         Selected := 0;
      end if;
      Show_Done := Shown;
      Changed;
   end On_Show_Toggled;

   procedure On_Show_Action
     (Action    : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Action, Parameter);
   begin
      if not Guard then
         --  The press of the Show Done List control over AT-SPI: a GTK 4
         --  check button carries no action of its own, so the control
         --  exposes this one, which toggles it exactly like a click —
         --  the toggled handler above does the rest
         Show_Check.Set_Active (not Show_Check.Get_Active);
      end if;
   end On_Show_Action;

   function On_Close_Request
     (Self : access Gtk.Window.Gtk_Window_Record'Class) return Boolean
   is
      pragma Unreferenced (Self);
   begin
      Quit_Requested := True;
      return True;
   end On_Close_Request;

   procedure On_Window_Destroy
     (Self : access Gtk.Widget.Gtk_Widget_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      Quit_Requested := True;
   end On_Window_Destroy;

   procedure Select_Todo (Index : Natural) is
      Idx : Natural := Index;
   begin
      if Idx not in 1 .. Last then
         return;
      end if;
      if Idx = Selected and then Editing = 0 then
         --  Already selected: nothing changes, and the edition the row
         --  may hold goes on
         return;
      end if;
      if Editing /= 0 then
         --  Selecting another todo leaves the edit input: the edition
         --  commits first, like the blur of a real user
         Commit_Edition;
         if Deleted_By_Commit = Idx then
            --  The clicked todo is the one the edition destroyed
            --  (committed empty): there is nothing left to select
            return;
         elsif Deleted_By_Commit /= 0 and then Deleted_By_Commit < Idx then
            --  The edited todo went: what was clicked moved up one slot
            Idx := Idx - 1;
         end if;
      end if;
      if Idx not in 1 .. Last then
         return;
      end if;
      Selected := Idx;
      --  The rows are not rebuilt: the row a scenario is pressing stays
      --  alive, only the highlight and the controls follow
      Update_State;
   end Select_Todo;

   --  View -------------------------------------------------------------------
   --  The rows are rebuilt on every model change: it keeps the visible
   --  state and the accessible names trivially synchronised with the
   --  model, and the handlers stateless.

   --  Ensure_Row builds the row of a position the first time it is
   --  needed, then refreshes what depends on the model: the title, the
   --  state class, the accessible name and the edition rendering.
   --  Place_Row puts it in the list its todo belongs to, at the rank it
   --  holds there; Detach_Row takes it out, the widget staying alive
   --  for a later reuse.

   procedure Create_Row (Index : Positive) is
      Row    : Gtk.List_Box_Row.Gtk_List_Box_Row;
      Line   : Gtk.Box.Gtk_Box;
      Label  : Gtk.Label.Gtk_Label;
      Editor : Gtk.GEntry.Gtk_Entry;
      Focus_Ctl : Gtk.Event_Controller_Focus.Gtk_Event_Controller_Focus;
      Select_Action : Glib.Simple_Action.Gsimple_Action;
      Row_Group     : Glib.Simple_Action_Group.Gsimple_Action_Group;
      Edit_Submit   : Glib.Simple_Action.Gsimple_Action;
      Editor_Group  : Glib.Simple_Action_Group.Gsimple_Action_Group;
      No_Param      : constant Glib.Variant.Gvariant_Type := null;
   begin
      --  The row is the semantic list item (AT-SPI role list item,
      --  G080): named with the todo title, and the target of a press
      --  selecting the todo.
      Gtk.List_Box_Row.Gtk_New (Row);
      --  Our own reference: a row is a widget of the pool, and taking it
      --  out of its list (a todo that moved, or went) must not destroy
      --  it — an accessibility client may still hold its node, and a
      --  reused row keeps the accessibility tree stable.
      Glib.Object.Ref (Glib.Object.GObject_Record (Row.all)'Access);
      Row.Set_Name ("row:" & Img (Index));

      --  The row's select action: exposed on the AT-SPI Action
      --  interface, resolved back to a todo index by the handler
      Glib.Simple_Action.G_New (Select_Action, "select", No_Param);
      Select_Action.On_Activate (On_Select_Action'Unrestricted_Access);
      Glib.Simple_Action_Group.G_New (Row_Group);
      Row_Group.Add_Action
        (Glib.Simple_Action.Implements_Gaction.To_Interface (Select_Action));
      Row.Insert_Action_Group
        ("todo",
         Glib.Simple_Action_Group.Implements_Gaction_Group.To_Interface
           (Row_Group));

      Gtk.Box.Gtk_New (Line, Orientation_Horizontal, 6);
      Row.Set_Child (Line);

      Gtk.Label.Gtk_New (Label, "");
      Label.Set_Hexpand (True);
      Label.Set_Xalign (0.0);
      Line.Append (Label);

      --  The edition input lives with the row it edits, hidden until an
      --  edition opens: the edition replaces the item rendering by the
      --  "Edit todo" field, focused, holding the current title
      Gtk.GEntry.Gtk_New (Editor);
      Editor.Set_Hexpand (True);
      Set_Accessible_Name (Editor, "Edit todo");
      Editor.On_Activate (On_Edit_Activate'Unrestricted_Access);
      Gtk.Event_Controller_Focus.Gtk_New (Focus_Ctl);
      Focus_Ctl.On_Leave (On_Edit_Focus_Out'Unrestricted_Access);
      Editor.Add_Controller (Focus_Ctl);
      Line.Append (Editor);

      --  The commit of the edition input, exposed as a submit action
      --  over AT-SPI (the bridge names it "editor.submit"): what the
      --  enter step activates, like the New task field's own. The
      --  group sits on the row's line box, not on the entry, for the
      --  same reason the creation line's sits on the header box.
      Glib.Simple_Action.G_New (Edit_Submit, "submit", No_Param);
      Edit_Submit.On_Activate (On_Edit_Submit'Unrestricted_Access);
      Glib.Simple_Action_Group.G_New (Editor_Group);
      Editor_Group.Add_Action
        (Glib.Simple_Action.Implements_Gaction.To_Interface (Edit_Submit));
      Line.Insert_Action_Group
        ("editor",
         Glib.Simple_Action_Group.Implements_Gaction_Group.To_Interface
           (Editor_Group));

      Rows (Index)              := Row;
      Row_Labels (Index)        := Label;
      Row_Editors (Index)       := Editor;
      Actions_For_Todos (Index) := Select_Action;
      Row_Pool_Created          := Positive'Max (Row_Pool_Created, Index);
   end Create_Row;

   procedure Ensure_Row (Index : Positive) is
      Title : constant String := Title_Of (Index);
   begin
      if Rows (Index) = null then
         Create_Row (Index);
      end if;

      if Row_Labels (Index).Get_Text /= Title then
         Row_Labels (Index).Set_Text (Title);
         --  The listitem is named with the todo title, the way the
         --  scenario addresses it
         Set_Accessible_Name (Rows (Index), Title);
      end if;

      --  A todo still to be done is blue, a completed one green and
      --  struck through; the selection adds the bold aspect on top.
      --  The colours and the strikethrough are CSS classes, so that a
      --  title is never parsed as markup.
      if Done (Index) then
         if Row_Labels (Index).Has_Css_Class ("todo-title") then
            Row_Labels (Index).Remove_Css_Class ("todo-title");
         end if;
         Row_Labels (Index).Add_Css_Class ("done-title");
      else
         if Row_Labels (Index).Has_Css_Class ("done-title") then
            Row_Labels (Index).Remove_Css_Class ("done-title");
         end if;
         Row_Labels (Index).Add_Css_Class ("todo-title");
      end if;

      --  An edition still open keeps its rendering (it commits before
      --  any model change, so this is a safety net)
      if Editing = Index then
         Row_Editors (Index).Set_Text (Title);
         Set_Editing_Rendering (Index, True);
      else
         Set_Editing_Rendering (Index, False);
      end if;
   end Ensure_Row;

   procedure Place_Row (Index : Positive) is
      use type Gtk.Widget.Gtk_Widget;
      Wanted  : constant Gtk.List_Box.Gtk_List_Box :=
                  (if Done (Index) then Done_List else Todo_List);
      Parent  : constant Gtk.Widget.Gtk_Widget := Rows (Index).Get_Parent;
      Rank    : Natural := 0;
   begin
      --  The rank of the todo among the todos of its own list, in
      --  creation order: a completed todo takes its place in the Done
      --  list, not the last one
      for J in 1 .. Index - 1 loop
         if Done (J) = Done (Index) then
            Rank := Rank + 1;
         end if;
      end loop;
      if Parent = Gtk.Widget.Gtk_Widget (Wanted) then
         --  Already in the right list, and the model order never
         --  changes: nothing to move
         return;
      end if;
      if Parent /= null then
         Gtk.List_Box.Gtk_List_Box (Parent).Remove (Rows (Index));
      end if;
      Wanted.Insert (Rows (Index), Glib.Gint (Rank));
   end Place_Row;

   procedure Detach_Row (Index : Positive) is
      use type Gtk.Widget.Gtk_Widget;
      Parent : constant Gtk.Widget.Gtk_Widget := Rows (Index).Get_Parent;
   begin
      if Parent /= null then
         Gtk.List_Box.Gtk_List_Box (Parent).Remove (Rows (Index));
      end if;
   end Detach_Row;

   procedure Update_Rows is
   begin
      --  Todos appear in their creation order, whatever their
      --  completion state: a done todo sits in the Done list, an undone
      --  one in the To do list. The rows are reused position by
      --  position, never rebuilt: a model change creates, moves or
      --  takes a row away, it does not destroy the accessibility nodes
      --  of the todos the user still sees.
      for I in 1 .. Last loop
         Ensure_Row (I);
         Place_Row (I);
      end loop;
      for I in Last + 1 .. Row_Pool_Created loop
         Detach_Row (I);
      end loop;
   end Update_Rows;

   procedure Update_State is
      Has_Selection : constant Boolean := Selected in 1 .. Last;
   begin
      --  The Done zone goes away as a whole — title, list, frame and
      --  the Forget control — when the Show control is unchecked; the
      --  To do zone then takes the whole width.
      Done_Zone.Set_Visible (Show_Done);

      --  The selected todo is highlighted, and it alone. The class is
      --  only touched when it has to change: a style change is a
      --  accessibility event, and the interface is meant to be stable.
      for I in 1 .. Last loop
         if Selected = I then
            if not Row_Labels (I).Has_Css_Class ("selected-title") then
               Row_Labels (I).Add_Css_Class ("selected-title");
            end if;
         elsif Row_Labels (I).Has_Css_Class ("selected-title") then
            Row_Labels (I).Remove_Css_Class ("selected-title");
         end if;
      end loop;

      --  The interface is stable: a control with no meaning in the
      --  current state stays in place and is disabled
      Complete_Button.Set_Sensitive (Has_Selection);
      Edit_Button.Set_Sensitive (Has_Selection);
      Delete_Button.Set_Sensitive (Has_Selection);
      Forget_Button.Set_Sensitive (Any_Done);

      if Counter_Label.Get_Text /= Counter_Text then
         Counter_Label.Set_Text (Counter_Text);
      end if;

      --  The checked state of the two-state control follows the model.
      --  It is only set when it differs, so that the programmatic set
      --  never reads back as a user's toggle (On_Show_Toggled returns
      --  early when the control already shows the model's state).
      if Show_Check.Get_Active /= Show_Done then
         Show_Check.Set_Active (Show_Done);
      end if;
   end Update_State;

   procedure Refresh is
   begin
      Guard := True;
      Update_Rows;
      Update_State;
      Guard := False;
   end Refresh;

   --  Persistence ------------------------------------------------------------
   --  The display state of the Done zone is persisted like the todos: an
   --  application restarted with the zone collapsed starts collapsed, so
   --  the file exists even with no todo.

   procedure Save_Todos is
      File : Ada.Text_IO.File_Type;
   begin
      Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, State_File_Name);
      Ada.Text_IO.Put_Line
        (File, "S " & (if Show_Done then "on" else "off"));
      for I in 1 .. Last loop
         Ada.Text_IO.Put_Line
           (File, (if Done (I) then "D " else "U ") & Title_Of (I));
      end loop;
      Ada.Text_IO.Close (File);
   exception
      when Ada.Text_IO.Use_Error | Ada.Text_IO.Name_Error =>
         --  No writable state file: the run goes on, unpersisted
         if Ada.Text_IO.Is_Open (File) then
            Ada.Text_IO.Close (File);
         end if;
   end Save_Todos;

   procedure Load_Todos is
      use Ada.Text_IO;
      File : File_Type;
      Line : String (1 .. 1024);
      Len  : Natural;
   begin
      if not Ada.Directories.Exists (State_File_Name) then
         return;
      end if;

      Open (File, In_File, State_File_Name);
      while not End_Of_File (File) loop
         Get_Line (File, Line, Len);
         if Len > 2 then
            if Line (1 .. 2) = "S " then
               Show_Done := Line (3 .. Len) = "on";
            elsif Line (1 .. 2) = "U " or else Line (1 .. 2) = "D " then
               --  A duplicate title in the file is refused, like a
               --  duplicate creation: the list stays sound
               if Add (Line (3 .. Len)) then
                  Done (Last) := Line (1) = 'D';
               end if;
            end if;
         end if;
      end loop;
      Close (File);
   exception
      when Name_Error | Use_Error =>
         --  Unreadable state file: a fresh app
         if Is_Open (File) then
            Close (File);
         end if;
   end Load_Todos;

   --  Main -------------------------------------------------------------------

   Css : constant String :=
     ".to-do-zone { border: 1px solid #195ac8; border-radius: 8px;"
     & " padding: 8px; }"
     & ".done-zone { border: 1px solid #207a3c; border-radius: 8px;"
     & " padding: 8px; }"
     & ".zone-list { min-height: 140px; }"
     & ".todo-title { color: #195ac8; }"
     & ".done-title { color: #207a3c; text-decoration-line: line-through; }"
     & ".selected-title { font-weight: bold; }"
     --  The status bar reads as the bottom band of the window: a
     --  darker panel under a darker top edge, a lit bottom one, the
     --  bevel of an inset field
     & ".status-bar { background-color: #e4e7eb;"
     & " border-top: 1px solid #b0b7bf; border-bottom: 1px solid #ffffff;"
     & " border-radius: 4px; padding: 6px; }";

begin
   Gtk.Main.Init;

   --  The dressing of the zones, the status bar and the two todo states
   Gtk.Css_Provider.Gtk_New (Css_Provider);
   Gtk.Css_Provider.Load_From_String (Css_Provider, Css);
   Gtk.Style_Context.Add_Provider_For_Display
     (Gdk.Display.Get_Default,
      Gtk.Css_Provider.Implements_Gtk_Style_Provider.To_Interface
        (Css_Provider),
      600);

   Load_Todos;

   Gtk.Window.Gtk_New (Win);
   Win.Set_Title ("ToDoMVC");
   Win.Set_Default_Size (760, 560);

   Gtk.Box.Gtk_New (Root_Box, Orientation_Vertical, 8);
   Win.Set_Child (Root_Box);

   --  Header: the creation line — the field, then Create — and the Show
   --  Done List control ------------------------------------------------
   Gtk.Box.Gtk_New (Header_Box, Orientation_Horizontal, 8);
   Root_Box.Append (Header_Box);

   Gtk.GEntry.Gtk_New (New_Todo);
   New_Todo.Set_Placeholder_Text ("What needs to be done?");
   Set_Accessible_Name (New_Todo, "New task");
   New_Todo.Set_Name ("new-todo");
   New_Todo.Set_Hexpand (True);
   New_Todo.On_Activate (On_New_Todo_Activate'Unrestricted_Access);
   Header_Box.Append (New_Todo);

   --  The commit of the creation line, exposed as a submit action over
   --  AT-SPI: what the enter step activates, its carrier when the
   --  keyboard synthesis is not reliable (a Wayland desktop routes it
   --  to the compositor's focused window, not to this one). The group
   --  sits on the header box, not on the entry: the GTK 4 bridge does
   --  not merge a widget action group into an entry's a11y node, while
   --  it does for a box (the backend walks up to it, cf.
   --  Atspi_Submit_Action); the bridge names the action "entry.submit".
   declare
      No_Param : constant Glib.Variant.Gvariant_Type := null;
      Group    : Glib.Simple_Action_Group.Gsimple_Action_Group;
   begin
      Glib.Simple_Action.G_New (New_Submit_Action, "submit", No_Param);
      New_Submit_Action.On_Activate (On_New_Submit'Unrestricted_Access);
      Glib.Simple_Action_Group.G_New (Group);
      Group.Add_Action
        (Glib.Simple_Action.Implements_Gaction.To_Interface
           (New_Submit_Action));
      Header_Box.Insert_Action_Group
        ("entry",
         Glib.Simple_Action_Group.Implements_Gaction_Group.To_Interface
           (Group));
   end;

   Gtk.Button.Gtk_New (Create_Button, "Create");
   Set_Accessible_Name (Create_Button, "Create");
   Create_Button.Set_Name ("create");
   Create_Button.On_Clicked (On_Create_Clicked'Unrestricted_Access);
   Create_Button.On_Activate (On_Create_Activate'Unrestricted_Access);
   Header_Box.Append (Create_Button);

   --  The Done zone display: the toolkit's two-state control, whose
   --  role (checkbox), name and checked state are the ones the
   --  scenarios target (G015, G045). Checked on a fresh application.
   Gtk.Check_Button.Gtk_New_With_Label (Show_Check, "Show Done List");
   Set_Accessible_Name (Show_Check, "Show Done List");
   Show_Check.Set_Name ("show-done");
   Show_Check.Set_Active (Show_Done);
   Show_Check.On_Toggled (On_Show_Toggled'Unrestricted_Access);
   Header_Box.Append (Show_Check);

   --  A check button carries no action of its own over AT-SPI: the
   --  control exposes its own toggle, which is what a scenario's press
   --  activates (cf. On_Show_Action)
   declare
      No_Param   : constant Glib.Variant.Gvariant_Type := null;
      Show_Group : Glib.Simple_Action_Group.Gsimple_Action_Group;
   begin
      Glib.Simple_Action.G_New (Show_Toggle_Action, "toggle", No_Param);
      Show_Toggle_Action.On_Activate (On_Show_Action'Unrestricted_Access);
      Glib.Simple_Action_Group.G_New (Show_Group);
      Show_Group.Add_Action
        (Glib.Simple_Action.Implements_Gaction.To_Interface
           (Show_Toggle_Action));
      Show_Check.Insert_Action_Group
        ("show",
         Glib.Simple_Action_Group.Implements_Gaction_Group.To_Interface
           (Show_Group));
   end;

   --  The two zones, side by side, sharing the width equally ----------
   Gtk.Box.Gtk_New (Body_Box, Orientation_Horizontal, 10);
   Body_Box.Set_Homogeneous (True);
   Body_Box.Set_Vexpand (True);
   Root_Box.Append (Body_Box);

   --  To do zone: its list, then the controls that apply to it
   Gtk.Frame.Gtk_New (Todo_Zone, "To do");
   Todo_Zone.Set_Vexpand (True);
   Todo_Zone.Add_Css_Class ("to-do-zone");
   Gtk.Box.Gtk_New (Todo_Box, Orientation_Vertical, 6);
   Todo_Zone.Set_Child (Todo_Box);
   Body_Box.Append (Todo_Zone);

   Gtk.List_Box.Gtk_New (Todo_List);
   Set_Accessible_Name (Todo_List, "To do");
   Todo_List.Set_Name ("todo-list");
   Todo_List.Set_Selection_Mode (Selection_None);
   Todo_List.Set_Vexpand (True);
   Todo_List.Add_Css_Class ("zone-list");
   Todo_List.On_Row_Activated (On_Row_Activated'Unrestricted_Access);
   Todo_Box.Append (Todo_List);

   Gtk.Box.Gtk_New (Todo_Actions, Orientation_Horizontal, 6);
   Todo_Box.Append (Todo_Actions);

   Gtk.Button.Gtk_New (Complete_Button, "Complete");
   Set_Accessible_Name (Complete_Button, "Complete");
   Complete_Button.Set_Name ("complete");
   Complete_Button.Set_Sensitive (False);
   Complete_Button.On_Clicked (On_Complete_Clicked'Unrestricted_Access);
   Complete_Button.On_Activate (On_Complete_Activate'Unrestricted_Access);
   Todo_Actions.Append (Complete_Button);

   Gtk.Button.Gtk_New (Edit_Button, "Edit");
   Set_Accessible_Name (Edit_Button, "Edit");
   Edit_Button.Set_Name ("edit");
   Edit_Button.Set_Sensitive (False);
   Edit_Button.On_Clicked (On_Edit_Clicked'Unrestricted_Access);
   Edit_Button.On_Activate (On_Edit_Button_Activate'Unrestricted_Access);
   Todo_Actions.Append (Edit_Button);

   Gtk.Button.Gtk_New (Delete_Button, "Delete");
   Set_Accessible_Name (Delete_Button, "Delete");
   Delete_Button.Set_Name ("delete");
   Delete_Button.Set_Sensitive (False);
   Delete_Button.On_Clicked (On_Delete_Clicked'Unrestricted_Access);
   Delete_Button.On_Activate (On_Delete_Activate'Unrestricted_Access);
   Todo_Actions.Append (Delete_Button);

   --  Done zone: its list, then Forget, the completed purge
   Gtk.Frame.Gtk_New (Done_Zone, "Done");
   Done_Zone.Set_Vexpand (True);
   Done_Zone.Add_Css_Class ("done-zone");
   Gtk.Box.Gtk_New (Done_Box, Orientation_Vertical, 6);
   Done_Zone.Set_Child (Done_Box);
   Body_Box.Append (Done_Zone);

   Gtk.List_Box.Gtk_New (Done_List);
   Set_Accessible_Name (Done_List, "Done");
   Done_List.Set_Name ("done-list");
   Done_List.Set_Selection_Mode (Selection_None);
   Done_List.Set_Vexpand (True);
   Done_List.Add_Css_Class ("zone-list");
   Done_List.On_Row_Activated (On_Row_Activated'Unrestricted_Access);
   Done_Box.Append (Done_List);

   Gtk.Box.Gtk_New (Done_Actions, Orientation_Horizontal, 6);
   Done_Box.Append (Done_Actions);

   Gtk.Button.Gtk_New (Forget_Button, "Forget");
   Set_Accessible_Name (Forget_Button, "Forget");
   Forget_Button.Set_Name ("forget");
   Forget_Button.Set_Sensitive (False);
   Forget_Button.On_Clicked (On_Forget_Clicked'Unrestricted_Access);
   Forget_Button.On_Activate (On_Forget_Activate'Unrestricted_Access);
   Done_Actions.Append (Forget_Button);

   --  The status bar: the last row of the window, spanning its width,
   --  the counter's home
   Gtk.Box.Gtk_New (Status_Bar, Orientation_Horizontal, 6);
   Status_Bar.Set_Vexpand (False);
   Status_Bar.Add_Css_Class ("status-bar");
   Root_Box.Append (Status_Bar);

   Gtk.Label.Gtk_New (Counter_Label, "");
   Counter_Label.Set_Xalign (0.0);
   Counter_Label.Set_Hexpand (True);
   Status_Bar.Append (Counter_Label);

   Win.On_Close_Request (On_Close_Request'Unrestricted_Access);
   Win.On_Destroy (On_Window_Destroy'Unrestricted_Access);

   Refresh;
   Win.Set_Visible (True);
   Win.Present;
   --  The creation line holds the focus on a fresh application
   Focus (New_Todo);

   --  The event loop: one iteration blocks until a source is ready, then
   --  dispatches the ready sources of the highest priority. GTK 4 has no
   --  gtk_main any more, and GTK 4 applications do not have to be a
   --  GtkApplication: this is the plain main context loop. It must not be
   --  paced by a sleep — the accessibility bus, the toolkit and the
   --  deferred text changes of the AT-SPI bridge then queue up, and a
   --  control press reads a field whose value the previous step typed
   --  but that the loop has not dispatched yet.
   while not Quit_Requested loop
      declare
         Dispatched : constant Boolean :=
           Glib.Main.Main_Context_Iteration (May_Block => True);
         pragma Unreferenced (Dispatched);
      begin
         null;
      end;
   end loop;
   
end TodoMvc;
