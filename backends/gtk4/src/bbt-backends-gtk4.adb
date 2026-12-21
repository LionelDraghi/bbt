-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026, Lionel Draghi
-- -----------------------------------------------------------------------------
--  AT-SPI backend (Linux). Own libatspi binding: direct imports, no
--  dev headers required, accessibility bus connection lazy and
--  automatic, correlation with the launched application by process
--  id, with an application name fallback for wrapper processes.

with Ada.Calendar;          use Ada.Calendar;
with Ada.Characters.Handling;
with Ada.Directories;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Unchecked_Conversion;
with BBT_Backends.Polling; use BBT_Backends.Polling;
with Interfaces.C;          use Interfaces.C;
with Interfaces.C.Strings;
with System;
with GNAT.OS_Lib;

package body BBT.Backends.Gtk4 is

   App_Pid         : GNAT.OS_Lib.Process_Id;
   Target_Pid      : Integer := 0;
   Target_Name     : GNAT.OS_Lib.String_Access;
   Target_Name_Set : Boolean := False;
   --  Correlation key fallback: the simple name of the launched
   --  binary, for the applications that do not expose themselves
   --  under the launched pid (a python wrapper pattern: e.g.
   --  gnome-calculator shows up on the bus as another process)
   Observed        : Unbounded_String := Null_Unbounded_String;
   Last_Text       : Unbounded_String := Null_Unbounded_String;

   use type GNAT.OS_Lib.Process_Id;
   use type System.Address;

   procedure Atspi_Shutdown;
   --  Kills and reaps the currently launched application, if any.
   --  Forward declared for Atspi_Launch, which disposes of the
   --  previous application before spawning a new one: a scenario may
   --  spawn the app several times, and each launch must not leak the
   --  previous process (the runner only calls Shutdown at scenario
   --  boundaries).

   --  libatspi direct imports (no dev headers installed): exactly the
   --  calls a canonical tree walk needs. Correlation is by process id
   --  — the spawned binary IS the application (no intermediate
   --  launcher), so its pid is stable.

   function Atspi_Get_Desktop (D : int) return System.Address;
   pragma Import (C, Atspi_Get_Desktop, "atspi_get_desktop");

   function Atspi_Accessible_Get_Child_Count
     (Obj : System.Address) return int;
   pragma Import (C, Atspi_Accessible_Get_Child_Count,
                     "atspi_accessible_get_child_count");

   function Atspi_Accessible_Get_Child_At_Index
     (Obj : System.Address; Index : int) return System.Address;
   pragma Import (C, Atspi_Accessible_Get_Child_At_Index,
                     "atspi_accessible_get_child_at_index");

   function Atspi_Accessible_Get_Parent
     (Obj : System.Address; Error : System.Address) return System.Address;
   pragma Import (C, Atspi_Accessible_Get_Parent,
                     "atspi_accessible_get_parent");
   --  Returns a new reference, like Get_Child_At_Index

   function Atspi_Accessible_Get_Name
     (Obj : System.Address; Error : System.Address) return System.Address;
   pragma Import (C, Atspi_Accessible_Get_Name,
                     "atspi_accessible_get_name");

   function Atspi_Accessible_Get_Process_Id
     (Obj : System.Address; Error : System.Address) return int;
   pragma Import (C, Atspi_Accessible_Get_Process_Id,
                     "atspi_accessible_get_process_id");

   function Atspi_Accessible_Get_Role
     (Obj : System.Address; Error : System.Address) return int;
   pragma Import (C, Atspi_Accessible_Get_Role,
                     "atspi_accessible_get_role");

   function Atspi_Accessible_Get_State_Set
     (Obj : System.Address) return System.Address;
   pragma Import (C, Atspi_Accessible_Get_State_Set,
                     "atspi_accessible_get_state_set");

   --  AtspiState values (Atspi-2.0 enum, verified by introspection):
   --  ENABLED = 8; GTK 4 never emits it, see the .ads mapping note;
   --  SENSITIVE = 24 is GTK 4's user-visible "enabled" state.

   Scope_Role : Unbounded_String := Null_Unbounded_String;
   Scope_Name : Unbounded_String := Null_Unbounded_String;
   --  The container of the scope clause of the step being run (cf.
   --  Find_Scoped)

   Role_Push_Button : constant int := 43;
   Role_Dialog      : constant int := 16;
   Role_Text        : constant int := 61;
   Role_List        : constant int := 31;
   Role_List_Item   : constant int := 32;
   Role_List_Box    : constant int := 98;
   Role_Check_Box   : constant int := 7;
   Role_Spin_Button : constant int := 52;
   Role_Slider      : constant int := 51;
   Role_Grouping    : constant int := 99;
   --  The menu family of the Editor witness (G100), measured on the
   --  same enumeration: MENU = 33, MENU_BAR = 34, MENU_ITEM = 35
   Role_Menu        : constant int := 33;
   Role_Menu_Bar    : constant int := 34;
   Role_Menu_Item   : constant int := 35;
   --  GTK 4 keeps no widget for the status bar the ARIA `status`
   --  region describes (GtkStatusbar still exists — deprecated since
   --  4.10, to be removed in GTK 5 — and exposes three nameless
   --  PANELs; ARIA's role maps to AT-SPI 54 there, which no GTK 4
   --  widget emits). What GTK 4 does grant a status region is the
   --  same projection `region` uses: a GtkFrame, exposed as GROUPING
   --  and nameable through its accessible name — measured, where the
   --  accessible LABEL property of a plain box is dropped. Both words
   --  therefore answer that role, told apart by their names, the way
   --  `list` and `listbox` already share one (cf. Same_Role).
   --  The section a designer draws — a named region holding a group of
   --  controls. ARIA's `region` has no AT-SPI counterpart: the closest
   --  role is GROUPING, which GTK 4 emits for a GtkFrame (a plain box
   --  is GENERIC, exposed as a nameless PANEL, and keeps no accessible
   --  name — measured). The webapp keeps the `role="region"`
   --  attribute; GTK 4 answers GROUPING, named by the frame's
   --  accessible name.
   --  The valued widget of G085: a GtkScale carries the SLIDER role
   --  and the Value interface, its current value the one the
   --  `Volume` slider step sets and reads (verified by introspection,
   --  as the role ids above).
   --  LIST_BOX exists in the AtspiRoleType enumeration, but no GTK 4
   --  widget emits it: GtkListBox carries the LIST role, its rows the
   --  LIST_ITEM one. The `listbox` and `list` words therefore resolve
   --  to the same pair (cf. Same_Role), and `option` to the row role:
   --  what tells a choice list from a plain one is the selection the
   --  items carry, not a distinct role.
   State_Sensitive  : constant int := 24;
   State_Selected   : constant int := 23;
   State_Checked    : constant int := 4;
   State_Focused    : constant int := 12;
   --  SHOWING = 25: the values follow the AtspiStateType enumeration
   --  of atspi-constants.h, where SENSITIVE is 24 and SHOWING the next
   --  one. A window that was destroyed but whose accessible node still
   --  lingers is unmapped but not removed at once, and only this state
   --  tells a live window from a dying one (the Mixer witness's
   --  confirmation, destroyed as the story dismisses it).
   State_Showing    : constant int := 25;

   function Atspi_State_Set_Contains
     (Set : System.Address; State : int) return int;
   pragma Import (C, Atspi_State_Set_Contains, "atspi_state_set_contains");

   function Atspi_Action_Do_Action
     (Obj : System.Address; Index : int; Error : System.Address)
     return int;
   pragma Import (C, Atspi_Action_Do_Action, "atspi_action_do_action");

   --  The action list of an object's AT-SPI Action interface, to
   --  resolve an action by name (window.close on frames, cf. G095).
   --  Never a fixed index: the reachable action set depends on the
   --  toolkit version.
   function Atspi_Action_Get_N_Actions
     (Obj : System.Address; Error : System.Address) return int;
   pragma Import (C, Atspi_Action_Get_N_Actions,
                     "atspi_action_get_n_actions");

   function Atspi_Action_Get_Action_Name
     (Obj   : System.Address;
      Index : int;
      Error : System.Address) return System.Address;
   pragma Import (C, Atspi_Action_Get_Action_Name,
                     "atspi_action_get_action_name");

   function Atspi_Accessible_Get_Editable_Text
     (Obj : System.Address; Error : System.Address) return System.Address;
   pragma Import (C, Atspi_Accessible_Get_Editable_Text,
                     "atspi_accessible_get_editable_text");

   --  Set the whole contents of an editable field: the backend side of
   --  the GUI "I type `text` into the `name` textbox" action (G035),
   --  i.e. a semantic value set, not key injection. The returned
   --  interface reference is owned by the caller (unref it).
   function Atspi_Editable_Text_Set_Text_Contents
     (Obj   : System.Address;
      Text  : Interfaces.C.Strings.chars_ptr;
      Error : System.Address) return int;
   pragma Import (C, Atspi_Editable_Text_Set_Text_Contents,
                     "atspi_editable_text_set_text_contents");

   --  The Value interface of a valued widget (slider, spinbutton):
   --  the G085 semantic value set and the value read back. The
   --  interface getter returns a new reference (unref it), null when
   --  the widget carries no value; the C prototype (docs.gtk.org/
   --  atspi2) is gdouble atspi_value_get_current_value (AtspiValue
   --  *obj, GError **error) and gboolean
   --  atspi_value_set_current_value (AtspiValue *obj, gdouble
   --  new_value, GError **error).
   function Atspi_Accessible_Get_Value_Iface
     (Obj : System.Address; Error : System.Address) return System.Address;
   pragma Import (C, Atspi_Accessible_Get_Value_Iface,
                     "atspi_accessible_get_value_iface");

   --  The Text interface, the field family's value read (G080): char*
   --  atspi_text_get_text (AtspiText *obj, gint start_offset, gint
   --  end_offset, GError **error), an end offset of -1 reading to the
   --  end; the returned string is allocated, C_String_Of frees it.

   function Atspi_Accessible_Get_Text_Iface
     (Obj : System.Address; Error : System.Address) return System.Address;
   pragma Import (C, Atspi_Accessible_Get_Text_Iface,
                     "atspi_accessible_get_text_iface");

   function Atspi_Text_Get_Text
     (Obj : System.Address; Start, Stop : int; Error : System.Address)
     return System.Address;
   pragma Import (C, Atspi_Text_Get_Text, "atspi_text_get_text");

   function Atspi_Value_Get_Current_Value
     (Obj : System.Address; Error : System.Address) return double;
   pragma Import (C, Atspi_Value_Get_Current_Value,
                     "atspi_value_get_current_value");

   function Atspi_Value_Set_Current_Value
     (Obj : System.Address; Value : double; Error : System.Address)
     return int;
   pragma Import (C, Atspi_Value_Set_Current_Value,
                     "atspi_value_set_current_value");

   --  The keyboard synthesis of the accessibility stack itself
   --  (atspi_generate_keyboard_event, the virtual keyboards API of
   --  the AT-SPI device event controller): the submission key of an
   --  entry, pressed and released. The synthesis is delegated to
   --  the accessibility daemon, so no windowing call is made here;
   --  on a stack where the daemon cannot inject (e.g. Wayland without
   --  compositor support), the call is accepted but has no effect.
   --  ATSPI_KEY_PRESSRELEASE = 2 (AtspiKeySynthType, verified on
   --  docs.gtk.org/atspi2: PRESS = 0, RELEASE = 1, PRESSRELEASE = 2,
   --  SYM = 3, STRING = 4). An earlier version passed 3 — the SYM
   --  form — which reads the keycode argument as an X keysym: 36 is
   --  the dollar sign, so the daemon synthesized "$" instead of
   --  Return, and no submission ever happened.
   Atspi_Key_Pressrelease : constant int := 2;
   --  The X keycode of Return on the evdev layout, the keycode
   --  argument of the PRESSRELEASE form (the SYM form takes a
   --  keysym — 65293 for Return — but the daemon's on-the-fly keysym
   --  generation has limited reliability per the AT-SPI doc, so the
   --  hardware keycode form is used).
   Return_Keycode        : constant long := 36;

   --  C prototype (docs.gtk.org/atspi2): gboolean
   --  atspi_generate_keyboard_event (glong keyval,
   --  const gchar *keystring, AtspiKeySynthType synth_type,
   --  GError **error). The keystring argument is only read by the
   --  STRING form; keyval is a glong, and the error location is
   --  part of the profile, so it must be passed (NULL here).
   function Atspi_Generate_Keyboard_Event
     (Keycode   : long;
      Keystring : Interfaces.C.Strings.chars_ptr;
      Synth     : int;
      Error     : System.Address) return int;
   pragma Import (C, Atspi_Generate_Keyboard_Event,
                     "atspi_generate_keyboard_event");

   procedure G_Object_Unref (Obj : System.Address);
   pragma Import (C, G_Object_Unref, "g_object_unref");

   procedure G_Free (P : System.Address);
   pragma Import (C, G_Free, "g_free");

   --  A libatspi-returned C string, once read, is released with
   --  g_free (the string transferred to us is glib-allocated).

   function To_Chars is
     new Ada.Unchecked_Conversion
       (System.Address, Interfaces.C.Strings.chars_ptr);

   function C_String_Of (P : System.Address) return String is
   begin
      if P = System.Null_Address then
         return "";
      end if;
      declare
         Text : constant String :=
           Interfaces.C.Strings.Value (To_Chars (P));
      begin
         G_Free (P);
         return Text;
      end;
   end C_String_Of;

   --  The current value of a valued widget, as the scenario reads it:
   --  the integer form when the value is whole, the level format of
   --  the witness state file.
   function Atspi_Value_Text_Of (Obj : System.Address) return String is
      Iface : constant System.Address :=
        Atspi_Accessible_Get_Value_Iface (Obj, System.Null_Address);
   begin
      if Iface = System.Null_Address then
         return "";
      end if;
      declare
         V : constant double :=
           Atspi_Value_Get_Current_Value (Iface, System.Null_Address);
         Whole : constant Integer := Integer (V);
      begin
         G_Object_Unref (Iface);
         if double (Whole) = V then
            return Ada.Strings.Fixed.Trim
              (Integer'Image (Whole), Ada.Strings.Both);
         else
            return Ada.Strings.Fixed.Trim
              (double'Image (V), Ada.Strings.Both);
         end if;
      end;
   end Atspi_Value_Text_Of;

   --  Is that desktop application ours? by pid first, then by the
   --  simple name of the launched binary.

   function Correlates (App_Name : String; App_Pid_On_Bus : int)
                        return Boolean is
   begin
      return (Target_Pid > 0
                and then Integer (App_Pid_On_Bus) = Target_Pid)
        or else (Target_Name_Set and then App_Name = Target_Name.all);
   end Correlates;

   --  The application's window frame: a window of the process the
   --  backend launched (correlation by pid), optionally title-matched.
   --  The caller owns the returned reference.

   function Window_Of (Expected_Title : String) return System.Address is
      Desktop : constant System.Address := Atspi_Get_Desktop (0);
   begin
      if Desktop = System.Null_Address then
         return System.Null_Address;
      end if;
      for A in 1 .. Atspi_Accessible_Get_Child_Count (Desktop) loop
         declare
            App : constant System.Address :=
              Atspi_Accessible_Get_Child_At_Index (Desktop, int (A - 1));
         begin
            if App /= System.Null_Address
              and then Correlates
                         (C_String_Of
                            (Atspi_Accessible_Get_Name
                               (App, System.Null_Address)),
                          Atspi_Accessible_Get_Process_Id
                            (App, System.Null_Address))
            then
               for W in 1 .. Atspi_Accessible_Get_Child_Count (App) loop
                  declare
                     Frame : constant System.Address :=
                       Atspi_Accessible_Get_Child_At_Index
                         (App, int (W - 1));
                  begin
                     if Frame /= System.Null_Address then
                        if Expected_Title = ""
                          or else C_String_Of
                                    (Atspi_Accessible_Get_Name
                                       (Frame, System.Null_Address))
                              = Expected_Title
                        then
                           G_Object_Unref (App);
                           return Frame;
                        end if;
                        G_Object_Unref (Frame);
                     end if;
                  end;
               end loop;
            end if;
            if App /= System.Null_Address then
               G_Object_Unref (App);
            end if;
         end;
      end loop;
      return System.Null_Address;
   end Window_Of;

   function Same_Role (Observed, Wanted : int) return Boolean is
     (Observed = Wanted
      or else (Observed = Role_List_Box and then Wanted = Role_List)
      or else (Observed = Role_List and then Wanted = Role_List_Box));
   --  The vocabulary role is matched on the role the toolkit reports,
   --  never on a role only the specification knows: a LIST_BOX node
   --  answers a `list` lookup and conversely, since GTK 4 reports
   --  both GtkListBox kinds under the LIST role.

   --  Depth-first search for a node of role Role. When Name_Text is
   --  empty, any node of the role matches: the caller owns the
   --  returned reference, every visited node is unref'd.
   --
   --  Note: the lookup key is the accessible name, always compared
   --  when provided. An earlier version toked a -1 "no name" flag,
   --  and every named lookup silently degraded to the first node of
   --  the role in tree order — it went unnoticed as long as the
   --  suite widgets were unique per role (two same-role lists
   --  exposed it, cf. G080).

   function Find_Role_Named
     (Obj : System.Address; Role : int; Name_Text : String)
     return System.Address
   is
      Child, Found : System.Address;
   begin
      if Obj = System.Null_Address then
         return System.Null_Address;
      end if;
      for C in 1 .. Atspi_Accessible_Get_Child_Count (Obj) loop
         Child := Atspi_Accessible_Get_Child_At_Index (Obj, int (C - 1));
         if Child /= System.Null_Address then
            if Same_Role (Atspi_Accessible_Get_Role (Child,
                                                     System.Null_Address),
                          Role)
              and then (Name_Text = ""
                        or else C_String_Of
                                  (Atspi_Accessible_Get_Name
                                     (Child, System.Null_Address))
                              = Name_Text)
            then
               return Child;
            end if;
            Found := Find_Role_Named (Child, Role, Name_Text);
            G_Object_Unref (Child);
            if Found /= System.Null_Address then
               return Found;
            end if;
         end if;
      end loop;
      return System.Null_Address;
   end Find_Role_Named;



   --  The window's rendered text content: the accessible names of the
   --  window subtree (GTK 4 labels carry their text as accessible
   --  name). The root reference belongs to the caller.

   function Gather_Text (Obj : System.Address) return String is
      --  The node's own text: its Text interface content when it
      --  carries one (a text view, an entry — the Editor witness's
      --  buffer is one, and its content is in no accessible name),
      --  else its accessible name. Then its subtree, the labels of
      --  the widgets it groups.
      Own   : Unbounded_String := Null_Unbounded_String;
      Iface : constant System.Address :=
                Atspi_Accessible_Get_Text_Iface (Obj, System.Null_Address);
   begin
      if Iface /= System.Null_Address then
         Own := To_Unbounded_String
                  (C_String_Of
                     (Atspi_Text_Get_Text
                        (Iface, 0, -1, System.Null_Address)));
         G_Object_Unref (Iface);
      end if;
      if Own = Null_Unbounded_String then
         Own := To_Unbounded_String
                  (C_String_Of
                     (Atspi_Accessible_Get_Name (Obj, System.Null_Address)));
      end if;
      declare
         Text : Unbounded_String := Own;
      begin
         for C in 1 .. Atspi_Accessible_Get_Child_Count (Obj) loop
            declare
               Child : constant System.Address :=
                 Atspi_Accessible_Get_Child_At_Index (Obj, int (C - 1));
            begin
               if Child /= System.Null_Address then
                  Append (Text, " " & Gather_Text (Child));
                  G_Object_Unref (Child);
               end if;
            end;
         end loop;
         return To_String (Text);
      end;
   end Gather_Text;

   function Scan_For_Window (Expected_Title : String) return Boolean is
      Frame : constant System.Address := Window_Of (Expected_Title);
   begin
      if Frame = System.Null_Address then
         return False;
      end if;
      Observed := To_Unbounded_String
        (C_String_Of (Atspi_Accessible_Get_Name (Frame, System.Null_Address)));
      G_Object_Unref (Frame);
      return True;
   end Scan_For_Window;

   procedure Atspi_Launch (Binary_Path : String) is
      Binary : GNAT.OS_Lib.String_Access :=
        new String'(Binary_Path);
      Binary_List : constant GNAT.OS_Lib.Argument_List :=
        [Binary];
   begin
      --  A still running application from an earlier run step is
      --  killed first: two applications would compete for the
      --  accessibility bus (and the same todos.state).
      Atspi_Shutdown;

      App_Pid := GNAT.OS_Lib.Non_Blocking_Spawn
        (Binary_Path, Binary_List);
      GNAT.OS_Lib.Free (Binary);
      if App_Pid = GNAT.OS_Lib.Invalid_Pid then
         raise No_Backend_Available with "cannot launch " & Binary_Path;
      end if;
      Target_Pid := GNAT.OS_Lib.Pid_To_Integer (App_Pid);
      Target_Name := new String'
        (Ada.Directories.Simple_Name (Binary_Path));
      Target_Name_Set := True;
   end Atspi_Launch;

   --  The window appearance step follows an application launch: the
   --  fresh GTK 4 registration on the accessibility registry takes
   --  whole seconds on a loaded session (the ToDoMVC witness notes),
   --  so this step alone gets a longer deadline than Harness_Deadline.
   --  The 12.0 value is the one that preceded 93c7e9e, which reduced
   --  Harness_Deadline to 2.0 and broke the first scenario of the
   --  shared suite on CI; 6.0 had been judged insufficient before that.
   Window_Appears_Deadline : constant Duration := 12.0;

   function Atspi_Window_Appears (Expected_Title : String := "") return Boolean is
      function Try return Boolean is
        (Scan_For_Window (Expected_Title));
      function Poll is new Eventually (Try);
   begin
      Observed := Null_Unbounded_String;
      return Poll (Timeout => Window_Appears_Deadline);
   end Atspi_Window_Appears;

   function Atspi_Observed_Title return String is
   begin
      return To_String (Observed);
   end Atspi_Observed_Title;

   function App_Node return System.Address is
      Desktop : constant System.Address := Atspi_Get_Desktop (0);
   begin
      if Desktop = System.Null_Address then
         return System.Null_Address;
      end if;
      for A in 1 .. Atspi_Accessible_Get_Child_Count (Desktop) loop
         declare
            App : constant System.Address :=
              Atspi_Accessible_Get_Child_At_Index (Desktop, int (A - 1));
         begin
            if App /= System.Null_Address
              and then Correlates
                         (C_String_Of
                            (Atspi_Accessible_Get_Name
                               (App, System.Null_Address)),
                          Atspi_Accessible_Get_Process_Id
                            (App, System.Null_Address))
            then
               return App;
            end if;
            if App /= System.Null_Address then
               G_Object_Unref (App);
            end if;
         end;
      end loop;
      return System.Null_Address;
   end App_Node;

   --  The root of the widget searches. It is the whole application,
   --  not its first window: a widget living in a dialog window — a
   --  second toplevel of the same process, like the confirmation of
   --  the Mixer witness (cf. G025) — is a child of the application,
   --  not of the main window, so a first-frame root never reached it.
   --  The caller owns the returned reference, as with Window_Of.
   function Widget_Root return System.Address is
     (App_Node);

   --  The steps below poll the accessibility tree within the harness
   --  deadline: the application window appears, then its subtree
   --  builds, and a previous step may still be propagating.

   function Atspi_Window_Contains (Expected : String) return Boolean is
      function Try return Boolean is
         App : constant System.Address := App_Node;
      begin
         if App = System.Null_Address then
            return False;
         end if;
         --  The window text of the application: every window of
         --  the application in the tree — a dialog opens in its
         --  own window (unlike a DOM dialog, which stays in the
         --  parent document's text).
         declare
            Text : constant String := Gather_Text (App);
         begin
            G_Object_Unref (App);
            Last_Text := To_Unbounded_String (Text);
            return Ada.Strings.Fixed.Index (Text, Expected) /= 0;
         end;
      end Try;
      function Poll is new Eventually (Try);
   begin
      Last_Text := Null_Unbounded_String;
      return Poll;
   end Atspi_Window_Contains;

   function Observed_Text return String is
   begin
      return To_String (Last_Text);
   end Observed_Text;

   pragma Unreferenced (Observed_Text);

   function Button_Named (Name : String) return Boolean is
      Deadline : constant Time := Clock + 6.0;
      Frame    : System.Address;
      Button   : System.Address;
   begin
      while Clock < Deadline loop
         Frame := Window_Of ("");
         if Frame /= System.Null_Address then
            Button := Find_Role_Named
                         (Frame, Role_Push_Button, Name);
            G_Object_Unref (Frame);
            if Button /= System.Null_Address then
               G_Object_Unref (Button);
               return True;
            end if;
         end if;
         delay 0.2;
      end loop;
      return False;
   end Button_Named;

   pragma Unreferenced (Button_Named);

   function Button_Enabled (Name : String) return Boolean is
      Deadline : constant Time := Clock + 6.0;
      Frame    : System.Address;
      Button   : System.Address;
      Enabled  : Boolean := False;
   begin
      while Clock < Deadline loop
         Frame := Window_Of ("");
         if Frame /= System.Null_Address then
            Button := Find_Role_Named
                         (Frame, Role_Push_Button, Name);
            G_Object_Unref (Frame);
            if Button /= System.Null_Address then
               Enabled := Atspi_State_Set_Contains
                            (Atspi_Accessible_Get_State_Set (Button),
                             State_Sensitive) /= 0;
               G_Object_Unref (Button);
               return Enabled;
            end if;
         end if;
         delay 0.2;
      end loop;
      return False;
   end Button_Enabled;

   pragma Unreferenced (Button_Enabled);

   function Press_Button (Name : String) return Boolean is
      Deadline : constant Time := Clock + 6.0;
      Frame    : System.Address;
      Button   : System.Address;
   begin
      while Clock < Deadline loop
         Frame := Window_Of ("");
         if Frame /= System.Null_Address then
            Button := Find_Role_Named
                         (Frame, Role_Push_Button, Name);
            G_Object_Unref (Frame);
            if Button /= System.Null_Address then
               declare
                  Done : constant Boolean :=
                    Atspi_Action_Do_Action
                      (Button, 0, System.Null_Address) /= 0;
               begin
                  G_Object_Unref (Button);
                  return Done;
               end;
            end if;
         end if;
         delay 0.2;
      end loop;
      return False;
   end Press_Button;

   pragma Unreferenced (Press_Button);

   --  The application node: the desktop application of the process
   --  the backend launched. The caller owns the returned reference.
   function Dialog_Appears (Expected_Name : String := "") return Boolean is
      Deadline : constant Time := Clock + 6.0;
      App      : System.Address;
      Found    : System.Address;
   begin
      while Clock < Deadline loop
         App := App_Node;
         if App /= System.Null_Address then
            Found := Find_Role_Named
                       (App, Role_Dialog, Expected_Name);
            G_Object_Unref (App);
            if Found /= System.Null_Address then
               G_Object_Unref (Found);
               return True;
            end if;
         end if;
         delay 0.2;
      end loop;
      return False;
   end Dialog_Appears;

   pragma Unreferenced (Dialog_Appears);

   --  Depth-first search for a text field named Name (rôle text —
   --  GTK 4 maps Entry and PasswordEntry to that role, Q022).

   function Find_Text_Field_Named
     (Obj : System.Address; Name : String) return System.Address
   is
      Child, Found : System.Address;
   begin
      if Obj = System.Null_Address then
         return System.Null_Address;
      end if;
      for C in 1 .. Atspi_Accessible_Get_Child_Count (Obj) loop
         Child := Atspi_Accessible_Get_Child_At_Index (Obj, int (C - 1));
         if Child /= System.Null_Address then
            if Atspi_Accessible_Get_Role (Child, System.Null_Address)
                 = Role_Text
              and then C_String_Of
                         (Atspi_Accessible_Get_Name
                            (Child, System.Null_Address)) = Name
            then
               return Child;
            end if;
            Found := Find_Text_Field_Named (Child, Name);
            G_Object_Unref (Child);
            if Found /= System.Null_Address then
               return Found;
            end if;
         end if;
      end loop;
      return System.Null_Address;
   end Find_Text_Field_Named;

   function Text_Field_Named
     (Name : String; Password : Boolean := False) return Boolean
   is
      pragma Unreferenced (Password);
      --  GTK 4 does not distinguish password fields by role (Q022):
      --  both projections match role text; the password variant of
      --  the scenario resolves through the same search.
      Deadline : constant Time := Clock + 6.0;
      App      : System.Address;
      Field    : System.Address;
   begin
      while Clock < Deadline loop
         App := App_Node;
         if App /= System.Null_Address then
            Field := Find_Text_Field_Named (App, Name);
            G_Object_Unref (App);
            if Field /= System.Null_Address then
               G_Object_Unref (Field);
               return True;
            end if;
         end if;
         delay 0.2;
      end loop;
      return False;
   end Text_Field_Named;

   pragma Unreferenced (Text_Field_Named);

   function Field_Focused (Name : String) return Boolean is
      Deadline : constant Time := Clock + 6.0;
      App      : System.Address;
      Field    : System.Address;
   begin
      while Clock < Deadline loop
         App := App_Node;
         if App /= System.Null_Address then
            Field := Find_Text_Field_Named (App, Name);
            G_Object_Unref (App);
            if Field /= System.Null_Address then
               declare
                  Focused : constant Boolean :=
                    Atspi_State_Set_Contains
                      (Atspi_Accessible_Get_State_Set (Field),
                       State_Focused) /= 0;
               begin
                  G_Object_Unref (Field);
                  return Focused;
               end;
            end if;
         end if;
         delay 0.2;
      end loop;
      return False;
   end Field_Focused;

   pragma Unreferenced (Field_Focused);

   procedure Atspi_Shutdown is
      Status  : GNAT.OS_Lib.Process_Id;
      Success : Boolean;
   begin
      if Target_Pid > 0 then
         GNAT.OS_Lib.Kill (App_Pid);
         GNAT.OS_Lib.Wait_Process (Status, Success);
         Target_Pid := 0;
         Target_Name_Set := False;
         GNAT.OS_Lib.Free (Target_Name);
      end if;
   end Atspi_Shutdown;

   --  The index of the action named Name in the AT-SPI Action
   --  interface of Obj, -1 when none is exposed. The search is by
   --  name: the reachable action set depends on the toolkit version
   --  (cf. G095), so no fixed index.
   function Atspi_Action_Named (Obj : System.Address; Name : String)
                                return int
   is
   begin
      for A in 0 .. Atspi_Action_Get_N_Actions
                      (Obj, System.Null_Address) - 1
      loop
         if C_String_Of (Atspi_Action_Get_Action_Name
                           (Obj, A, System.Null_Address)) = Name
         then
            return A;
         end if;
      end loop;
      return -1;
   end Atspi_Action_Named;

   --  The index of the field's own submit action, -1 when none is
   --  exposed. A field that can commit may expose that commit as an
   --  action of its own — the same one its Return handling runs — in
   --  an action group of the widget: the GTK 4 bridge then names it
   -- "<group>.submit" (cf. the witness app's "entry.submit"), so the
   -- match carries the group prefix or not.
   function Atspi_Action_Index_Of (Obj : System.Address; Name : String) return int is
   begin
      for A in 0 .. Atspi_Action_Get_N_Actions
                      (Obj, System.Null_Address) - 1
      loop
         declare
            Action_Name : constant String :=
              C_String_Of (Atspi_Action_Get_Action_Name
                             (Obj, A, System.Null_Address));
         begin
            if Action_Name = Name
              or else
                (Action_Name'Length >= Name'Length + 1
                 and then Action_Name
                   (Action_Name'Last - Name'Length .. Action_Name'Last)
                   = "." & Name)
            then
               return A;
            end if;
         end;
      end loop;
      return -1;
   end Atspi_Action_Index_Of;

   function Atspi_Submit_Action (Obj : System.Address) return int is
   begin
      return Atspi_Action_Index_Of (Obj, "submit");
   end Atspi_Submit_Action;

   --  The application's windows the user can see: the children of the
   --  application node in the SHOWING state (cf. State_Showing). The
   --  caller owns the returned reference, as with Window_Of.
   function Is_Showing (Node : System.Address) return Boolean is
     (Node /= System.Null_Address
        and then Atspi_State_Set_Contains
                   (Atspi_Accessible_Get_State_Set (Node),
                    State_Showing) /= 0);

   function Showing_Window_Count (App : System.Address) return int is
      Count : int := 0;
   begin
      if App = System.Null_Address then
         return 0;
      end if;
      for W in 1 .. Atspi_Accessible_Get_Child_Count (App) loop
         declare
            Frame : constant System.Address :=
              Atspi_Accessible_Get_Child_At_Index (App, int (W - 1));
         begin
            if Frame /= System.Null_Address then
               if Is_Showing (Frame) then
                  Count := Count + 1;
               end if;
               G_Object_Unref (Frame);
            end if;
         end;
      end loop;
      return Count;
   end Showing_Window_Count;

   function Showing_Window (App : System.Address) return System.Address is
   begin
      if App = System.Null_Address then
         return System.Null_Address;
      end if;
      for W in 1 .. Atspi_Accessible_Get_Child_Count (App) loop
         declare
            Frame : constant System.Address :=
              Atspi_Accessible_Get_Child_At_Index (App, int (W - 1));
         begin
            if Frame = System.Null_Address then
               null;
            elsif Is_Showing (Frame) then
               return Frame;
            else
               G_Object_Unref (Frame);
            end if;
         end;
      end loop;
      return System.Null_Address;
   end Showing_Window;

   --  The G095 window close: the window.close action of the frame
   --  accessible — graceful, the application's own close path, its
   --  persistence hooks included — then the bounded wait for the
   --  window to leave the accessibility tree, and the process reaped
   --  when the application ended with its window. A stack that does
   --  not expose a close action gets the process-level close (the
   --  spec's fallback): the window is gone either way. The unnamed
   --  form closes the application's only window, and refuses (False)
   --  when the application exposes several: the name disambiguates.

   function Atspi_Close_Window
     (Title : String) return Boolean
   is
      App     : System.Address;
      Frame   : System.Address;
      Windows : int;

      function Gone return Boolean is
      begin
         --  The unnamed form watches the windows the user can see: a
         --  window being destroyed leaves no showing window behind,
         --  even while its node lingers in the tree.
         if Title = "" then
            declare
               Left_App : constant System.Address := App_Node;
            begin
               if Left_App = System.Null_Address then
                  return True;
               end if;
               declare
                  Left : constant int := Showing_Window_Count (Left_App);
               begin
                  G_Object_Unref (Left_App);
                  return Left = 0;
               end;
            end;
         end if;
         declare
            Left : constant System.Address := Window_Of (Title);
         begin
            if Left /= System.Null_Address then
               G_Object_Unref (Left);
               return False;
            end if;
            return True;
         end;
      end Gone;
      function Poll is new Eventually (Gone);

   begin
      if Title = "" then
         --  The unnamed form requires a single target window, one the
         --  user can see: a window being destroyed is not one, so a
         --  story that dismisses a dialog can still close the app's
         --  window by the plain form.
         App := App_Node;
         if App = System.Null_Address then
            return False;
         end if;
         Windows := Showing_Window_Count (App);
         if Windows > 1 then
            G_Object_Unref (App);
            return False;
         end if;
         Frame := Showing_Window (App);
         G_Object_Unref (App);
      else
         Frame := Window_Of (Title);
      end if;
      if Frame = System.Null_Address then
         return False;
      end if;

      declare
         Idx : constant int :=
                 Atspi_Action_Named (Frame, "window.close");
         Done : constant Boolean :=
           Idx >= 0
             and then Atspi_Action_Do_Action
                        (Frame, Idx, System.Null_Address) /= 0;
      begin
         G_Object_Unref (Frame);
         if not Done then
            --  No close action on this stack, or the action was
            --  refused: the process-level close of the spec fallback
            Atspi_Shutdown;
            return True;
         end if;
      end;

      if not Poll then
         return False;
      end if;

      --  Reap the application when it ended with its window; an
      --  application with other windows left open survives the step
      declare
         Left_App : constant System.Address := App_Node;
      begin
         if Left_App = System.Null_Address then
            Atspi_Shutdown;
         else
            G_Object_Unref (Left_App);
         end if;
      end;
      return True;
   end Atspi_Close_Window;


   --  -----------------------------------------------------------------------
   --  The MVP role set: the user visible vocabulary (button, textbox,
   --  dialog) mapped on the AT-SPI role ids. Unknown roles answer -1,
   --  and never match any node in the tree.

   function Atspi_Role_Of (T : String) return int is
   begin
      if    T = "button"  then return Role_Push_Button;
      elsif T = "textbox" then return Role_Text;
      elsif T = "dialog"  then return Role_Dialog;
      elsif T = "list"    then return Role_List;
      elsif T = "listbox" then return Role_List;
      elsif T = "listitem" then return Role_List_Item;
      elsif T = "option"   then return Role_List_Item;
      elsif T = "checkbox" then return Role_Check_Box;
      elsif T = "slider"  then return Role_Slider;
      elsif T = "spinbutton" then return Role_Spin_Button;
      elsif T = "region" then return Role_Grouping;
      elsif T = "menubar"  then return Role_Menu_Bar;
      elsif T = "menu"     then return Role_Menu;
      elsif T = "menuitem" then return Role_Menu_Item;
      elsif T = "status"   then return Role_Grouping;
      else return -1;
      end if;
   end Atspi_Role_Of;

   --  The scope clause of a widget step ("the `Volume` slider in the
   --  `Treble` region"): the container the lookups of the step are
   --  restricted to, empty for the whole application. Set by the
   --  runner before the step runs, cleared after it.

   function Find_Scoped
     (Root : System.Address; Role : String; Name_Text : String)
      return System.Address
   is
      Wanted : constant int := Atspi_Role_Of (Role);
   begin
      if Scope_Name = Null_Unbounded_String then
         return Find_Role_Named (Root, Wanted, Name_Text);
      end if;
      declare
         Container : System.Address;
         Found     : System.Address;
      begin
         Container := Find_Role_Named
                        (Root, Atspi_Role_Of (To_String (Scope_Role)),
                         To_String (Scope_Name));
         if Container = System.Null_Address then
            --  No container, no widget: a scoped lookup never falls
            --  back to the whole application
            return System.Null_Address;
         end if;
         Found := Find_Role_Named (Container, Wanted, Name_Text);
         G_Object_Unref (Container);
         return Found;
      end;
   end Find_Scoped;

   --  Generic form of the role based searches, used by the parent
   --  dispatch for the whole MVP widget vocabulary.

   function Atspi_Widget_Named (Role : String; Name : String) return Boolean is
      function Try return Boolean is
         Frame : constant System.Address := Widget_Root;
         Found : System.Address;
      begin
         if Frame = System.Null_Address then
            return False;
         end if;
         Found := Find_Scoped (Frame, Role, Name);
         G_Object_Unref (Frame);
         if Found /= System.Null_Address then
            G_Object_Unref (Found);
            return True;
         end if;
         return False;
      end Try;
      function Poll is new Eventually (Try);
   begin
      return Poll;
   end Atspi_Widget_Named;

   function Atspi_Widget_Enabled
     (Role : String; Name : String) return Boolean
   is
      Widget : System.Address := System.Null_Address;

      function Present return Boolean is
         Frame : constant System.Address := Widget_Root;
         Found : System.Address;
      begin
         if Frame /= System.Null_Address then
            Found := Find_Scoped (Frame, Role, Name);
            G_Object_Unref (Frame);
            Widget := Found;
         end if;
         return Widget /= System.Null_Address;
      end Present;

      function Enabled return Boolean is
         In_State : constant Boolean :=
           Atspi_State_Set_Contains
             (Atspi_Accessible_Get_State_Set (Widget),
              State_Sensitive) /= 0;
      begin
         G_Object_Unref (Widget);
         Widget := System.Null_Address;
         return In_State;
      end Enabled;

      function Poll is new Eventually_Get (Present   => Present,
                                           Observed  => Enabled);
   begin
      return Poll;
   end Atspi_Widget_Enabled;

   --  The selected state of the named widget: the STATE_SELECTED of a
   --  list row, i.e. the item of a choice list the user has chosen
   --  (G045). Read like the enabled state: the widget presence is
   --  waited for, the state is read once at that moment, the running
   --  action having already settled in the application.

   function Atspi_Widget_Selected
     (Role : String; Name : String) return Boolean
   is
      Widget : System.Address := System.Null_Address;

      function Present return Boolean is
         Frame : constant System.Address := Widget_Root;
         Found : System.Address;
      begin
         if Frame /= System.Null_Address then
            Found := Find_Scoped (Frame, Role, Name);
            G_Object_Unref (Frame);
            Widget := Found;
         end if;
         return Widget /= System.Null_Address;
      end Present;

      function Selected return Boolean is
         In_State : constant Boolean :=
           Atspi_State_Set_Contains
             (Atspi_Accessible_Get_State_Set (Widget),
              State_Selected) /= 0;
      begin
         G_Object_Unref (Widget);
         Widget := System.Null_Address;
         return In_State;
      end Selected;

      function Poll is new Eventually_Get (Present   => Present,
                                           Observed  => Selected);
   begin
      return Poll;
   end Atspi_Widget_Selected;

   --  The checked state of the named widget: the STATE_CHECKED of a
   --  toggle control, i.e. the aria-checked of a checkbox (G045).

   function Atspi_Widget_Checked
     (Role : String; Name : String) return Boolean
   is
      Widget : System.Address := System.Null_Address;

      function Present return Boolean is
         Frame : constant System.Address := Widget_Root;
         Found : System.Address;
      begin
         if Frame /= System.Null_Address then
            Found := Find_Scoped (Frame, Role, Name);
            G_Object_Unref (Frame);
            Widget := Found;
         end if;
         return Widget /= System.Null_Address;
      end Present;

      function Checked return Boolean is
         In_State : constant Boolean :=
           Atspi_State_Set_Contains
             (Atspi_Accessible_Get_State_Set (Widget),
              State_Checked) /= 0;
      begin
         G_Object_Unref (Widget);
         Widget := System.Null_Address;
         return In_State;
      end Checked;

      function Poll is new Eventually_Get (Present   => Present,
                                           Observed  => Checked);
   begin
      return Poll;
   end Atspi_Widget_Checked;

   --  The focus assertion of "the focus is on the `name` role"
   --  (G030): the named widget is the one that holds the keyboard
   --  focus. Focus is platform state, not an accessibility property:
   --  it is the STATE_FOCUSED bit the toolkit maintains on the
   --  focused accessible, read the way the enabled and selected
   --  states are. Unlike them, the bit cannot be read once the widget
   --  is present: the widget shows up in the tree well before the
   --  toolkit gives it the focus (the window activation, the initial
   --  focus, and the focus coming back after Escape or a closed
   --  dialog all land a frame or more later), so waiting for the
   --  presence and reading the bit then reads it too early. Reading
   --  the bit is idempotent — no action is replayed, unlike the press
   --  steps Eventually_Get is meant for — so the bit itself is what
   --  is polled.

   function Atspi_Focused_Widget_Is
     (Role : String; Name : String) return Boolean
   is
      function Attempt return Boolean is
         Frame : constant System.Address := Widget_Root;
         Found : System.Address;
      begin
         if Frame = System.Null_Address then
            return False;
         end if;
         Found := Find_Scoped (Frame, Role, Name);
         G_Object_Unref (Frame);
         if Found = System.Null_Address then
            return False;
         end if;
         declare
            In_State : constant Boolean :=
              Atspi_State_Set_Contains
                (Atspi_Accessible_Get_State_Set (Found),
                 State_Focused) /= 0;
         begin
            G_Object_Unref (Found);
            return In_State;
         end;
      end Attempt;

      function Poll is new Eventually (Attempt);
   begin
      return Poll;
   end Atspi_Focused_Widget_Is;

   --  Semantic activation of the named widget: the first AT-SPI
   --  action of the first widget of role Role named Name.

   function Atspi_Press_Widget (Role : String; Name : String) return Boolean is
      Widget : System.Address := System.Null_Address;

      function Present return Boolean is
         Frame : constant System.Address := Widget_Root;
         Found : System.Address;
      begin
         if Frame /= System.Null_Address then
            Found := Find_Scoped (Frame, Role, Name);
            G_Object_Unref (Frame);
            Widget := Found;
         end if;
         return Widget /= System.Null_Address;
      end Present;

      function Pressed return Boolean is
         Done : constant Boolean :=
           Atspi_Action_Do_Action (Widget, 0, System.Null_Address) /= 0;
      begin
         G_Object_Unref (Widget);
         Widget := System.Null_Address;
         return Done;
      end Pressed;

      function Poll is new Eventually_Get (Present   => Present,
                                           Observed  => Pressed);
   begin
      return Poll;
   end Atspi_Press_Widget;

   --  Type the entry text into the named text field: find the field
   --  (role text, the GTK 4 mapping of entries and password entries),
   --  then set its contents through the EditableText interface — a
   --  semantic value set, never an injected key sequence. The field
   --  needs an (empty) text contents set even to clear it.

   function Atspi_Type_Into
     (Role : String; Name : String; Text : String) return Boolean
   is
      pragma Unreferenced (Role);
      --  The search is by accessible name on the role text mapping;
      --  the role word of the step is conformance only (cf. Q011).
      Widget : System.Address := System.Null_Address;

      function Present return Boolean is
         App   : constant System.Address := App_Node;
         Field : System.Address;
      begin
         if App /= System.Null_Address then
            Field := Find_Text_Field_Named (App, Name);
            G_Object_Unref (App);
            Widget := Field;
         end if;
         return Widget /= System.Null_Address;
      end Present;

      function Typed return Boolean is
         Editable : constant System.Address :=
           Atspi_Accessible_Get_Editable_Text (Widget, System.Null_Address);
         C_Text   : Interfaces.C.Strings.chars_ptr
           := Interfaces.C.Strings.New_String (Text);
         Done     : constant Boolean :=
           Atspi_Editable_Text_Set_Text_Contents
             (Obj   => Editable,
              Text  => C_Text,
              Error => System.Null_Address) /= 0;
      begin
         Interfaces.C.Strings.Free (C_Text);
         G_Object_Unref (Editable);
         G_Object_Unref (Widget);
         Widget := System.Null_Address;
         return Done;
      end Typed;

      function Poll is new Eventually_Get (Present   => Present,
                                           Observed  => Typed);
   begin
      return Poll;
   end Atspi_Type_Into;

   --  The G090 semantic stepping of a named valued widget: the
   --  application exposes its increment (and its decrement) as an
   --  action of its own — the same carrier as a submit (G035) — and
   --  the backend presses it (DoAction, G020): the scenario states
   --  the intent, the widget owns the arithmetic. No value set from
   --  the backend: its step size, its clamp and its wrap stay the
   --  widget's business, and a value-changed emission is the app's
   --  own reaction, whatever tier moved the control.

   function Atspi_Step_Widget
     (Role : String; Name : String; Action_Name : String) return Boolean
   is
      Widget : System.Address := System.Null_Address;

      function Present return Boolean is
         Frame : constant System.Address := Widget_Root;
         Found : System.Address;
      begin
         if Frame /= System.Null_Address then
            Found := Find_Scoped (Frame, Role, Name);
            G_Object_Unref (Frame);
            Widget := Found;
         end if;
         return Widget /= System.Null_Address;
      end Present;

      function Stepped return Boolean is
         Current : System.Address := Widget;
         Parent  : System.Address;
         Depth   : Natural := 0;
         Idx     : int;
         Done    : Boolean := False;
      begin
         loop
            Idx := Atspi_Action_Index_Of (Current, Action_Name);
            exit when Idx >= 0;
            exit when Depth = 4;
            Depth := Depth + 1;
            Parent := Atspi_Accessible_Get_Parent
                        (Current, System.Null_Address);
            if Current /= Widget then
               G_Object_Unref (Current);
            end if;
            exit when Parent = System.Null_Address;
            Current := Parent;
         end loop;
         if Idx < 0 then
            if Current /= Widget then
               G_Object_Unref (Current);
            end if;
            G_Object_Unref (Widget);
            Widget := System.Null_Address;
            return False;
         end if;
         Done := Atspi_Action_Do_Action
                   (Current, Idx, System.Null_Address) /= 0;
         if Current /= Widget then
            G_Object_Unref (Current);
         end if;
         G_Object_Unref (Widget);
         Widget := System.Null_Address;
         return Done;
      end Stepped;

      function Poll is new Eventually_Get (Present   => Present,
                                           Observed  => Stepped);
   begin
      return Poll;
   end Atspi_Step_Widget;

   --  The G085 semantic value set on a named valued widget: find the
   --  widget of role Role named Name, then set its Value interface
   --  current value — what the toolkit's own reaction to a user
   --  moving the control goes through, never an injected drag or key
   --  sequence. A value the toolkit clamps to the widget range is a
   --  toolkit fact: the set is confirmed by a read-back, so that a
   --  scenario asserting the value right after sees the clamped one.

   function Atspi_Set_Value
     (Role : String; Name : String; Value : String) return Boolean
   is
      Widget : System.Address := System.Null_Address;

      function Present return Boolean is
         Frame : constant System.Address := Widget_Root;
         Found : System.Address;
      begin
         if Frame /= System.Null_Address then
            Found := Find_Scoped (Frame, Role, Name);
            G_Object_Unref (Frame);
            Widget := Found;
         end if;
         return Widget /= System.Null_Address;
      end Present;

      function Set return Boolean is
         Iface : constant System.Address :=
           Atspi_Accessible_Get_Value_Iface (Widget, System.Null_Address);
      begin
         if Iface = System.Null_Address then
            G_Object_Unref (Widget);
            Widget := System.Null_Address;
            return False;
         end if;
         declare
            New_Value : double;
         begin
            New_Value := double'Value (Value);
            declare
               Done : constant Boolean :=
                 Atspi_Value_Set_Current_Value
                   (Iface, New_Value, System.Null_Address) /= 0;
               Read_Back : constant String := Atspi_Value_Text_Of (Widget);
            begin
               G_Object_Unref (Iface);
               G_Object_Unref (Widget);
               Widget := System.Null_Address;
               return Done and then Read_Back /= "";
            end;
         exception
            when Constraint_Error =>
               G_Object_Unref (Iface);
               G_Object_Unref (Widget);
               Widget := System.Null_Address;
               return False;
         end;
      end Set;

      function Poll is new Eventually_Get (Present   => Present,
                                           Observed  => Set);
   begin
      return Poll;
   end Atspi_Set_Value;

   --  The Enter of "I enter `text` into the `name` textbox" (G035):
   --  the value set of I type, then the submission of the value, as
   --  when a user presses Return in the field. The value set alone
   --  is not a submission, and no accessibility API activates a
   --  GTK 4 entry (no exposed action — the toolkit's own `activate`
   --  action is a silent no-op on an entry —, GrabFocus refused, a
   --  newline inserted through the editable text interface is
   --  filtered out). The carrier is therefore the application's:
   --  a field that exposes the commit as an action of its own —
   --  `submit`, the same one its Return handling runs, cf. the
   --  witness app — is committed through it, a semantic activation
   --  delivered whatever the windowing stack; a field that exposes
   --  none gets the keyboard synthesis of the accessibility stack
   --  itself, whose delivery depends on the desktop (below).

   function Atspi_Enter_Into
     (Role : String; Name : String; Text : String) return Boolean
   is
      pragma Unreferenced (Role);
      --  The search is by accessible name on the role text mapping;
      --  the role word of the step is conformance only (cf. Q011).
      Widget : System.Address := System.Null_Address;

      function Present return Boolean is
         App   : constant System.Address := App_Node;
         Field : System.Address;
      begin
         if App /= System.Null_Address then
            Field := Find_Text_Field_Named (App, Name);
            G_Object_Unref (App);
            Widget := Field;
         end if;
         return Widget /= System.Null_Address;
      end Present;

      function Entered return Boolean is
         Editable : constant System.Address :=
           Atspi_Accessible_Get_Editable_Text (Widget, System.Null_Address);
         C_Text   : Interfaces.C.Strings.chars_ptr
           := Interfaces.C.Strings.New_String (Text);
         Set_Done : constant Boolean :=
           Atspi_Editable_Text_Set_Text_Contents
             (Obj   => Editable,
              Text  => C_Text,
              Error => System.Null_Address) /= 0;
         Key_Done : Boolean;

         --  The node that carries the field's commit action, and the
         --  action's index. The field itself first, then the first
         --  ancestor exposing one: the GTK 4 bridge exposes a widget
         --  action group's actions on the group's widget only when its
         --  a11y node merges them (boxes do, entries and buttons do
         --  not), so the witness puts the submit action on the box
         --  grouping the field. Node comes back Null_Address when no
         --  ancestor up to the window exposes one. The caller unrefs
         --  Node when it is not Widget.
         procedure Find_Submit (Node : out System.Address; Idx : out int) is
            Current : System.Address := Widget;
            Parent  : System.Address;
            Depth   : Natural := 0;
         begin
            Node := System.Null_Address;
            Idx  := -1;
            loop
               Idx := Atspi_Submit_Action (Current);
               exit when Idx >= 0;
               exit when Depth = 4;
               Depth := Depth + 1;
               Parent := Atspi_Accessible_Get_Parent
                           (Current, System.Null_Address);
               if Current /= Widget then
                  G_Object_Unref (Current);
               end if;
               exit when Parent = System.Null_Address;
               Current := Parent;
            end loop;
            if Idx >= 0 then
               Node := Current;
            elsif Current /= Widget then
               G_Object_Unref (Current);
            end if;
         end Find_Submit;

         Submit_Node : System.Address;
         Submit_Idx  : int;
      begin
         --  Let the value set settle in the field before committing:
         --  the commit must be processed by the entry after its text
         --  changed, not concurrently. The keystring argument is not
         --  read by the PRESSRELEASE form (NULL).
         delay 0.2;
         Find_Submit (Submit_Node, Submit_Idx);
         if Submit_Node /= System.Null_Address then
            --  The field (or its grouping box) exposes the commit as
            --  an action of its own — the same one its Return handling
            --  runs, cf. the witness app: a semantic activation,
            --  delivered to this application whatever the windowing
            --  stack and whatever surface holds the focus.
            Key_Done := Atspi_Action_Do_Action
                          (Submit_Node, Submit_Idx, System.Null_Address) /= 0;
            if Submit_Node /= Widget then
               G_Object_Unref (Submit_Node);
            end if;
         else
            --  A field that exposes no submit action: the only external
            --  path to its Return handling is the keyboard synthesis of
            --  the accessibility stack itself (atspi_generate_keyboard_
            --  event, the virtual keyboards API — the same call onboard
            --  makes). The synthesis is delegated to the accessibility
            --  daemon, so no windowing call is made here; the daemon
            --  injects by its own environment: verified on
            --  at-spi2-core 2.62, the registryd takes the XTest route
            --  when WAYLAND_DISPLAY is unset, and the Wayland route
            --  otherwise (which reaches the compositor's focused
            --  window, needs compositor support, and cannot target the
            --  application of the step: synthesizing from a Wayland
            --  session is unreliable).
            Key_Done :=
              Atspi_Generate_Keyboard_Event
                (Keycode   => Return_Keycode,
                 Keystring => Interfaces.C.Strings.Null_Ptr,
                 Synth     => Atspi_Key_Pressrelease,
                 Error     => System.Null_Address) /= 0;
         end if;
         Interfaces.C.Strings.Free (C_Text);
         G_Object_Unref (Editable);
         G_Object_Unref (Widget);
         Widget := System.Null_Address;
         return Set_Done and then Key_Done;
      end Entered;

      function Poll is new Eventually_Get (Present   => Present,
                                           Observed  => Entered);
   begin
      return Poll;
   end Atspi_Enter_Into;

   --  The keyboard input of "I press the key `X`" (G060) and of the
   --  key combination (G105): the named key, or the combination, is
   --  synthesized by the accessibility device event controller into
   --  whichever widget holds the focus, so the application reacts the
   --  way it reacts to its user's keys, and nothing is asserted here.
   --
   --  The synthesis takes X keycodes, as the Return of G035 above
   --  does: hardware positions on the evdev layout, never keysyms
   --  (the daemon's on-the-fly keysym generation is documented as
   --  unreliable, cf. the Return_Keycode note). A scenario naming a
   --  character rather than a physical key therefore assumes that
   --  layout, the assumption the Return synthesis already makes.

   Atspi_Key_Press   : constant int := 0;
   Atspi_Key_Release : constant int := 1;
   --  The AtspiKeySynthType values around the PRESSRELEASE form the
   --  Return synthesis uses: a modifier is pressed, then released,
   --  the key itself pressed and released in between.

   Key_Unknown : constant long := -1;

   function Synthesized (Keycode : long; Synth : int) return Boolean is
     (Atspi_Generate_Keyboard_Event
        (Keycode   => Keycode,
         Keystring => Interfaces.C.Strings.Null_Ptr,
         Synth     => Synth,
         Error     => System.Null_Address) /= 0);
   --  One synthesis call, its answer as a Boolean

   function Keycode_Of (Name : String) return long;
   --  The X keycode of the named key, Key_Unknown when the name is
   --  not one the vocabulary knows

   function Keycode_Of (Name : String) return long is
      use Ada.Characters.Handling;
      N : constant String := To_Lower (Name);

      --  The three letter rows of the layout, in keycode order: the
      --  rows are physical, so alphabetical order would not do
      Row_Top    : constant String := "qwertyuiop";
      Row_Middle : constant String := "asdfghjkl";
      Row_Bottom : constant String := "zxcvbnm";

      function Position_In (Row : String; C : Character) return long;
      --  The offset of C in Row, Key_Unknown when it is not there

      function Position_In (Row : String; C : Character) return long is
      begin
         for I in Row'Range loop
            if Row (I) = C then
               return long (I - Row'First);
            end if;
         end loop;
         return Key_Unknown;
      end Position_In;

   begin
      if    N = "return" or else N = "enter" then
         return 36;
      elsif N = "escape" or else N = "esc" then
         return 9;
      elsif N = "tab" then
         return 23;
      elsif N = "backspace" then
         return 22;
      elsif N = "space" then
         return 65;
      elsif N = "delete" or else N = "del" then
         return 119;
      elsif N = "insert" then
         return 118;
      elsif N = "home" then
         return 110;
      elsif N = "end" then
         return 115;
      elsif N = "pageup" or else N = "page up" then
         return 112;
      elsif N = "pagedown" or else N = "page down" then
         return 117;
      elsif N = "up" then
         return 111;
      elsif N = "down" then
         return 116;
      elsif N = "left" then
         return 113;
      elsif N = "right" then
         return 114;
      elsif N'Length in 2 .. 3
        and then N (N'First) = 'f'
        and then (for all C of N (N'First + 1 .. N'Last)
                  => C in '0' .. '9')
      then
         declare
            Number : constant Integer :=
                       Integer'Value (N (N'First + 1 .. N'Last));
         begin
            --  F1 to F10 are contiguous, F11 and F12 sit apart
            if Number in 1 .. 10 then
               return 67 + long (Number) - 1;
            elsif Number = 11 then
               return 95;
            elsif Number = 12 then
               return 96;
            else
               return Key_Unknown;
            end if;
         end;
      elsif N'Length = 1 then
         declare
            C      : constant Character := N (N'First);
            Offset : long;
         begin
            --  The three letter rows, then the digit row, where '0'
            --  follows '9' instead of preceding '1'
            Offset := Position_In (Row_Top, C);
            if Offset /= Key_Unknown then
               return 24 + Offset;
            end if;
            Offset := Position_In (Row_Middle, C);
            if Offset /= Key_Unknown then
               return 38 + Offset;
            end if;
            Offset := Position_In (Row_Bottom, C);
            if Offset /= Key_Unknown then
               return 52 + Offset;
            end if;
            if C in '1' .. '9' then
               return 10 + long (Character'Pos (C)
                                 - Character'Pos ('1'));
            elsif C = '0' then
               return 19;
            else
               return Key_Unknown;
            end if;
         end;
      else
         return Key_Unknown;
      end if;
   end Keycode_Of;

   function Modifier_Code (Name : String) return long;
   --  The X keycode of the named modifier, Key_Unknown when the name
   --  is not one the vocabulary knows

   function Modifier_Code (Name : String) return long is
      use Ada.Characters.Handling;
      N : constant String := To_Lower (Name);
   begin
      if    N = "ctrl" or else N = "control" then
         return 37;
      elsif N = "shift" then
         return 50;
      elsif N = "alt" then
         return 64;
      elsif N = "meta" or else N = "super" or else N = "win" then
         return 133;
      else
         return Key_Unknown;
      end if;
   end Modifier_Code;

   Max_Modifiers : constant := 4;
   --  The most modifiers a combination may carry: no keyboard the
   --  harness runs on holds more

   function Atspi_Press_Key (Keys : String) return Boolean is
      Plus     : constant Natural :=
                   Ada.Strings.Fixed.Index (Keys, "+",
                                            Ada.Strings.Backward);
      Key_Name : constant String :=
                   (if Plus = 0 then Keys
                    else Keys (Plus + 1 .. Keys'Last));
      Mods     : constant String :=
                   (if Plus = 0 then ""
                    else Keys (Keys'First .. Plus - 1));
      Codes    : array (1 .. Max_Modifiers) of long :=
                   [others => Key_Unknown];
      Count    : Natural := 0;
      Done     : Boolean := True;

      procedure Send (Keycode : long; Synth : int) is
         Sent : constant Boolean := Synthesized (Keycode, Synth);
      begin
         --  Every call is made, a failed one included: a modifier
         --  left down would steer the steps that follow
         Done := Done and Sent;
      end Send;

   begin
      --  The modifiers first, left to right ("Ctrl+Shift+S" holds
      --  Ctrl, then Shift), released in reverse order once the key
      --  itself has been pressed and released
      if Mods /= "" then
         declare
            From : Positive := Mods'First;
         begin
            loop
               declare
                  Next : constant Natural :=
                           Ada.Strings.Fixed.Index
                             (Mods (From .. Mods'Last), "+");
                  Last : constant Natural :=
                           (if Next = 0 then Mods'Last else Next - 1);
                  Code : constant long :=
                           Modifier_Code (Mods (From .. Last));
               begin
                  if Code = Key_Unknown then
                     raise No_Backend_Available
                       with "unknown key modifier """
                          & Mods (From .. Last) & """ in """ & Keys
                          & """ (gtk4 holds Ctrl, Shift, Alt and Meta,"
                          & " cf. G060)";
                  end if;
                  Count := Count + 1;
                  if Count > Max_Modifiers then
                     raise No_Backend_Available
                       with "too many modifiers in """ & Keys
                          & """ (gtk4 holds at most"
                          & Natural'Image (Max_Modifiers) & ", cf. G060)";
                  end if;
                  Codes (Count) := Code;
                  exit when Next = 0;
                  From := Next + 1;
               end;
            end loop;
         end;
      end if;
      declare
         Key : constant long := Keycode_Of (Key_Name);
      begin
         if Key = Key_Unknown then
            raise No_Backend_Available
              with "unknown key name """ & Key_Name & """ in """
                 & Keys & """ (gtk4 injects the named keys and the"
                 & " single printable characters, cf. G060)";
         end if;
         for M in 1 .. Count loop
            Send (Codes (M), Atspi_Key_Press);
         end loop;
         Send (Key, Atspi_Key_Pressrelease);
         for M in reverse 1 .. Count loop
            Send (Codes (M), Atspi_Key_Release);
         end loop;
         if Count > 0 then
            --  Let the release settle before the step that follows:
            --  the daemon queues the events, so a key pressed while
            --  the release is still in flight reads as a combination
            --  (a Tab right after Ctrl+S arrives as Ctrl+Tab). Same
            --  settle delay as the Return of G035 above.
            delay 0.2;
         end if;
      end;
      return Done;
   end Atspi_Press_Key;

   --  The rendered text content of the named widget subtree: the
   --  same gathering as the window content, restricted to the
   --  widget of role Role named Name (list content checks, G080).

   function Atspi_Widget_Contains
     (Role, Name, Expected : String) return Boolean
   is
      function Try return Boolean is
         Frame : constant System.Address := Widget_Root;
         Found : System.Address;
      begin
         if Frame = System.Null_Address then
            return False;
         end if;
         Found := Find_Scoped (Frame, Role, Name);
         G_Object_Unref (Frame);
         if Found = System.Null_Address then
            return False;
         end if;
         declare
            Text : constant String := Gather_Text (Found);
            --  A valued widget (slider, spinbutton) carries no text
            --  of its own: its value read from the Value interface is
            --  what a content check matches, the read-back G085
            --  states ("the value widgets read back like any other
            --  content").
            Value : constant String := Atspi_Value_Text_Of (Found);
         begin
            G_Object_Unref (Found);
            Last_Text := To_Unbounded_String (Text);
            return Ada.Strings.Fixed.Index (Text, Expected) /= 0
              or else (Value /= "" and then
                         Ada.Strings.Fixed.Index (Value, Expected) /= 0);
         end;
      end Try;
      function Poll is new Eventually (Try);
   begin
      return Poll;
   end Atspi_Widget_Contains;

   --  A container's child count reads from a tree the toolkit updates
   --  asynchronously: a row inserted or removed a moment earlier may
   --  not be reflected yet, and the count then reads the old value —
   --  zero on a list that has just been filled. The count is therefore
   --  read over a settle window: the last two reads must agree, and
   --  the window has a floor, since two early reads agree on the stale
   --  value as well.
   Settle_Floor    : constant Duration := 0.4;
   Settle_Deadline : constant Duration := 2.5;
   Settle_Interval : constant Duration := 0.05;

   function Settled_Child_Count (Obj : System.Address) return Natural is
      Start    : constant Time := Clock;
      Deadline : constant Time := Start + Settle_Deadline;
      Seen     : int := Atspi_Accessible_Get_Child_Count (Obj);
      Read     : int;
   begin
      loop
         exit when Clock > Deadline;
         delay Settle_Interval;
         Read := Atspi_Accessible_Get_Child_Count (Obj);
         exit when Read = Seen and then Clock - Start >= Settle_Floor;
         Seen := Read;
      end loop;
      return Natural (Seen);
   end Settled_Child_Count;

   --  The named container widget holds no child (empty list checks,
   --  G080). The existence of the widget is polled first: a list
   --  only known to the builder is not an empty list.

   function Atspi_Widget_Is_Empty (Role, Name : String) return Boolean is
      Widget : System.Address := System.Null_Address;

      function Present return Boolean is
         Frame : constant System.Address := Widget_Root;
         Found : System.Address;
      begin
         if Frame /= System.Null_Address then
            Found := Find_Scoped (Frame, Role, Name);
            G_Object_Unref (Frame);
            Widget := Found;
         end if;
         return Widget /= System.Null_Address;
      end Present;

      function Empty return Boolean is
         Kids : constant Natural := Settled_Child_Count (Widget);
      begin
         G_Object_Unref (Widget);
         Widget := System.Null_Address;
         return Kids = 0;
      end Empty;

      function Poll is new Eventually_Get (Present   => Present,
                                           Observed  => Empty);
   begin
      return Poll;
   end Atspi_Widget_Is_Empty;

   function Atspi_Widget_Value_Is_Empty (Role, Name : String) return Boolean is
      Widget : System.Address := System.Null_Address;

      function Present return Boolean is
         Frame : constant System.Address := Widget_Root;
         Found : System.Address;
      begin
         if Frame /= System.Null_Address then
            Found := Find_Scoped (Frame, Role, Name);
            G_Object_Unref (Frame);
            Widget := Found;
         end if;
         return Widget /= System.Null_Address;
      end Present;

      function Value_Is_Empty return Boolean is
         Iface : constant System.Address :=
           Atspi_Accessible_Get_Text_Iface (Widget, System.Null_Address);
         Text  : constant String :=
           (if Iface = System.Null_Address
            then ""
            else C_String_Of
                   (Atspi_Text_Get_Text
                      (Iface, 0, -1, System.Null_Address)));
      begin
         if Iface /= System.Null_Address then
            G_Object_Unref (Iface);
         end if;
         G_Object_Unref (Widget);
         Widget := System.Null_Address;
         return Text = "";
      end Value_Is_Empty;
      --  The field's emptiness is its value's (G080's field family):
      --  the widget's own Text interface, not the subtree's names

      function Poll is new Eventually_Get (Present   => Present,
                                           Observed  => Value_Is_Empty);
   begin
      return Poll;
   end Atspi_Widget_Value_Is_Empty;

   function Atspi_Widget_Contains_Widget
     (Role, Name, Inner_Role, Inner_Name : String) return Boolean
   is
      function Try return Boolean is
         Root  : constant System.Address := Widget_Root;
         Outer : System.Address;
         Found : System.Address;
      begin
         if Root = System.Null_Address then
            return False;
         end if;
         Outer := Find_Role_Named (Root, Atspi_Role_Of (Role), Name);
         G_Object_Unref (Root);
         if Outer = System.Null_Address then
            return False;
         end if;
         Found := Find_Role_Named
                    (Outer, Atspi_Role_Of (Inner_Role), Inner_Name);
         G_Object_Unref (Outer);
         if Found /= System.Null_Address then
            G_Object_Unref (Found);
            return True;
         end if;
         return False;
      end Try;
      function Poll is new Eventually (Try);
   begin
      return Poll;
   end Atspi_Widget_Contains_Widget;

   function Atspi_Widget_Item_Count
     (Role, Name : String) return Natural
   is
      Widget : System.Address := System.Null_Address;

      function Present return Boolean is
         Frame : constant System.Address := Widget_Root;
         Found : System.Address;
      begin
         if Frame /= System.Null_Address then
            Found := Find_Scoped (Frame, Role, Name);
            G_Object_Unref (Frame);
            Widget := Found;
         end if;
         return Widget /= System.Null_Address;
      end Present;

      function Item_Count return int is
         Kids : constant Natural := Settled_Child_Count (Widget);
      begin
         G_Object_Unref (Widget);
         Widget := System.Null_Address;
         return int (Kids);
      end Item_Count;

      function Poll is new Eventually (Attempt => Present);
      --  The widget presence is waited for; the count is read once
      --  below, at the same moment as the presence holds
   begin
      if Poll then
         return Natural (Item_Count);
      else
         return 0;
      end if;
   end Atspi_Widget_Item_Count;

   --  -----------------------------------------------------------------------
   --  The dispatching primitives, one per root operation: thin
   --  wrappers on the local subprograms above, dispatched from
   --  BBT.Backends.Selected (set to Registered'Access by
   --  the bbt_gtk4 main).

   procedure Launch
     (The_Backend : in out Gtk4_Backend;
      Binary_Path : String)
   is
      pragma Unreferenced (The_Backend);
   begin
      Atspi_Launch (Binary_Path);
   end Launch;

   procedure Shutdown (The_Backend : in out Gtk4_Backend) is
      pragma Unreferenced (The_Backend);
   begin
      Atspi_Shutdown;
   end Shutdown;

   function Window_Appears
     (The_Backend : Gtk4_Backend; Expected_Title : String := "")
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Window_Appears (Expected_Title);
   end Window_Appears;

   function Observed_Title (The_Backend : Gtk4_Backend) return String is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Observed_Title;
   end Observed_Title;

   function Window_Contains
     (The_Backend : Gtk4_Backend; Expected : String) return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Window_Contains (Expected);
   end Window_Contains;

   function Widget_Named
     (The_Backend : Gtk4_Backend; Role : String; Name : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Widget_Named (Role, Name);
   end Widget_Named;

   function Widget_Enabled
     (The_Backend : Gtk4_Backend; Role : String; Name : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Widget_Enabled (Role, Name);
   end Widget_Enabled;

   function Widget_Selected
     (The_Backend : Gtk4_Backend; Role : String; Name : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Widget_Selected (Role, Name);
   end Widget_Selected;

   function Widget_Checked
     (The_Backend : Gtk4_Backend; Role : String; Name : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Widget_Checked (Role, Name);
   end Widget_Checked;

   function Press_Widget
     (The_Backend : Gtk4_Backend; Role : String; Name : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Press_Widget (Role, Name);
   end Press_Widget;

   function Widget_Contains
     (The_Backend : Gtk4_Backend; Role, Name, Expected : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Widget_Contains (Role, Name, Expected);
   end Widget_Contains;

   function Widget_Is_Empty
     (The_Backend : Gtk4_Backend; Role : String; Name : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Widget_Is_Empty (Role, Name);
   end Widget_Is_Empty;

   function Widget_Value_Is_Empty
     (The_Backend : Gtk4_Backend; Role : String; Name : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Widget_Value_Is_Empty (Role, Name);
   end Widget_Value_Is_Empty;

   function Widget_Item_Count
     (The_Backend : Gtk4_Backend; Role : String; Name : String)
      return Natural
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Widget_Item_Count (Role, Name);
   end Widget_Item_Count;

   function Widget_Contains_Widget
     (The_Backend : Gtk4_Backend;
      Role        : String;
      Name        : String;
      Inner_Role  : String;
      Inner_Name  : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Widget_Contains_Widget
               (Role, Name, Inner_Role, Inner_Name);
   end Widget_Contains_Widget;

   procedure Set_Scope
     (The_Backend : in out Gtk4_Backend; Role : String; Name : String)
   is
      pragma Unreferenced (The_Backend);
   begin
      Scope_Role := To_Unbounded_String (Role);
      Scope_Name := To_Unbounded_String (Name);
   end Set_Scope;

   procedure Clear_Scope (The_Backend : in out Gtk4_Backend) is
      pragma Unreferenced (The_Backend);
   begin
      Scope_Role := Null_Unbounded_String;
      Scope_Name := Null_Unbounded_String;
   end Clear_Scope;

   procedure Type_Into
     (The_Backend : in out Gtk4_Backend;
      Role        : String;
      Name        : String;
      Text        : String)
   is
      pragma Unreferenced (The_Backend);
   begin
      if not Atspi_Type_Into (Role, Name, Text) then
         raise No_Backend_Available
           with "cannot type into " & Name
              & " (no editable text field of that name)";
      end if;
   end Type_Into;

   procedure Enter_Into
     (The_Backend : in out Gtk4_Backend;
      Role        : String;
      Name        : String;
      Text        : String)
   is
      pragma Unreferenced (The_Backend);
   begin
      if not Atspi_Enter_Into (Role, Name, Text) then
         raise No_Backend_Available
           with "cannot enter into " & Name
              & " (no editable text field of that name, or neither a"
              & " submit action nor an accepted Return key synthesis,"
              & " cf. G035)";
      end if;
   end Enter_Into;

   procedure Set_Value
     (The_Backend : in out Gtk4_Backend;
      Role        : String;
      Name        : String;
      Value       : String)
   is
      pragma Unreferenced (The_Backend);
   begin
      if not Atspi_Set_Value (Role, Name, Value) then
         raise No_Backend_Available
           with "cannot set " & Name & " to " & Value
              & " (no valued widget of that name, or the value is not"
              & " a number, cf. G085)";
      end if;
   end Set_Value;

   overriding function Increment_Widget
     (The_Backend : Gtk4_Backend; Role : String; Name : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Step_Widget (Role, Name, "increment");
   end Increment_Widget;

   overriding function Decrement_Widget
     (The_Backend : Gtk4_Backend; Role : String; Name : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Step_Widget (Role, Name, "decrement");
   end Decrement_Widget;

   function Close_Window
     (The_Backend : Gtk4_Backend; Title : String := "")
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Close_Window (Title);
   end Close_Window;

   overriding function Focused_Widget_Is
     (The_Backend : Gtk4_Backend; Role : String; Name : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend);
   begin
      return Atspi_Focused_Widget_Is (Role, Name);
   end Focused_Widget_Is;

   overriding procedure Press_Key
     (The_Backend : in out Gtk4_Backend; Keys : String)
   is
      pragma Unreferenced (The_Backend);
   begin
      if not Atspi_Press_Key (Keys) then
         raise No_Backend_Available
           with "the accessibility daemon refused to inject """ & Keys
              & """ (the synthesis needs an X display the XTest route"
              & " reaches, cf. G060)";
      end if;
   end Press_Key;

end BBT.Backends.Gtk4;
