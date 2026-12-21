-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-- -----------------------------------------------------------------------------
--  GTK 4 implementation of the Editor witness app (cf. the behavior spec
--  in Apps/Editor/Editor.md), symmetric to the web one
--  (../web/src/editor.adb): same document model, same widget naming
--  contract, driven over the AT-SPI accessibility bus instead of a
--  browser's driver.
--
--  The subject matter of this witness is the focus. The keys the
--  application owns — the Ctrl accelerators, F10, F1, Enter and Escape —
--  are handled by a Gtk.Shortcut_Controller attached to the main window
--  and by the dialogs, never by a Gtk.Application accelerator: an
--  application accelerator also fires while a dialog has the focus, and
--  the spec requires the window accelerators to be window-scoped only. A
--  controller attached to the window the dialog belongs to is scoped to
--  the toplevel that holds the focus, so a key pressed in a dialog is
--  dialog-scoped, as the spec says.
--
--  Gtk.Main.Init first, an explicit window presentation, and the event
--  loop pumped with Main_Context_Iteration (GTK 4 has no gtk_main, and a
--  sleep-paced loop breaks the accessibility bus: the deferred text
--  changes of a field then queue up behind it).
--
--  Widget naming contract (cf. the spec's widget table): the visible text
--  and the accessible name are the same, and every name is set
--  explicitly, since GTK 4 does not propagate a widget's visible text as
--  the accessible name of every control.
--
--    window    "Editor"                     the one window
--    menubar   "Main menu"                  the popover menu bar, F10's
--                                           target
--    menu      "File", "Navigate", "Help"   one per bar item
--    menuitem  "New", "Open...", "Save", "Quit", "Go to Line...",
--              "About"                      built from the menu model
--    textbox   "Text"                       the document, multiline
--    status    "Status"                     file name, caret position,
--                                           "modified"
--    dialog    "Go to Line", "Open File", "About"
--    textbox   "Line number", "File name"   the dialogs' fields
--    button    "Go", "Open", "Cancel", "Close"  the dialogs' controls
--
--  The status bar is a box holding the status text. GTK 4 has no status
--  bar widget, and no way to give a widget a role of its own: a box is
--  what the toolkit exposes as a panel, and the label inside carries the
--  text a scenario reads.
--
--  The menus are a Gtk.Popover_Menu_Bar built from a Glib.Menu model, so
--  the menubar, menu and menuitem roles and the navigation inside them
--  (Left/Right between the menus, Up/Down between the items, Escape) are
--  the toolkit's. Each item names a detailed action ("win.new", ...)
--  resolved by the action group the window carries, so a menu item and
--  its accelerator run the same handler.
--
--  Four things the bar does not give for free, measured on the pinned
--  GTK 4.24 and added here:
--
--  - F10 and F1 are the window controller's. The bar itself cannot take
--    the focus (Grab_Focus answers False on it): F10 focuses the first
--    item of the bar, the toolkit convention, and F1 opens the Help menu
--    by activating its item. The bar items are a private widget class
--    (GtkPopoverMenuBarItem), so the app reaches them as plain
--    Gtk.Widgets, in model order, and opens a menu with
--    gtk_widget_activate — the binding does not expose it, the import is
--    here.
--  - A bar item carries no AT-SPI action of its own (measured: none),
--    while the document's `I press the File menuitem` step presses the
--    bar item — not the drop-down. Each bar item therefore carries a
--    "press" action group, which the bridge exposes as "menu.press-N":
--    the first action of the item, so the backend's press of action 0
--    reaches it and opens that item's menu.
--  - A menu's drop-down is a Gtk.Popover child of its item, carrying the
--    MENU role while the item carries the MENU ITEM one; the contract's
--    name is set on both.
--  - The drop-down's items are GtkModelButton instances, private to GTK,
--    and GTK gives them no accessible name at all (measured: an empty
--    name on each item of an opened File menu), so a scenario could not
--    read nor press them: Name_Menu_Items names them after the label
--    they display.
--
--  The dialogs are Gtk.Dialog instances built on each opening and
--  destroyed on dismissal: GTK 4 removed gtk_dialog_run, so they are
--  non-blocking, Enter and Escape run their response handler, and a
--  dismissed dialog returns the focus to where it was before it
--  opened, the caret unchanged. Reusing one instance across show/hide
--  cycles overflowed the stack on the second About (measured), hence
--  the build/destroy cycle. Gtk.Dialog is deprecated since GTK 4.10
--  but still bound and still reports the dialog role, which a plain
--  Gtk.Window does not (GTK 4 exposes no public role setter).
--
--  Enter in a dialog field is also exposed as a "submit" action of the
--  box holding the field, the carrier the other GTK 4 witnesses use: the
--  AT-SPI bridge merges a widget action group into a box, not into an
--  entry, and no accessibility API activates a GTK 4 entry.
-- ----------------------------------------------------------------------------

with Ada.Characters.Latin_1;
with Ada.Directories;
with Ada.Strings;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Interfaces.C;
with Interfaces.C.Strings;
with System;

with Glib;
with Glib.Main;
with Glib.Menu;
with Glib.Object;
with Glib.Simple_Action;
with Glib.Simple_Action_Group;
with Glib.Variant;

with Gtk.Box;
with Gtk.Callback_Action;
with Gtk.Dialog;
with Gtk.Enums;
with Gtk.Event_Controller;
with Gtk.Frame;
with Gtk.GEntry;
with Gtk.Label;
with Gtk.Main;
with Gtk.Popover;
with Gtk.Popover_Menu_Bar;
with Gtk.Scrolled_Window;
with Gtk.Shortcut;
with Gtk.Shortcut_Action;
with Gtk.Shortcut_Controller;
with Gtk.Shortcut_Trigger;
with Gtk.Text_Buffer;
with Gtk.Text_Iter;
with Gtk.Text_Mark;
with Gtk.Text_View;
with Gtk.Widget;
with Gtk.Window;

procedure Editor is

   package SU renames Ada.Strings.Unbounded;
   package Latin renames Ada.Characters.Latin_1;

   use Gtk.Enums;

   --  The binding hides the predefined operators of its private-from-
   --  Ada types behind its own declarations: the use type clauses bring
   --  the comparisons and the arithmetic of each type back in view
   use type Glib.Gboolean;
   use type Glib.Gint;
   use type Gtk.Dialog.Gtk_Dialog_Flags;
   use type Gtk.Dialog.Gtk_Response_Type;
   use type Gtk.Popover.Gtk_Popover;
   use type Gtk.Text_Mark.Gtk_Text_Mark;
   use type Gtk.Widget.Gtk_Widget;

   --  Model ------------------------------------------------------------------

   Default_File : constant String := "document.txt";
   --  The file a buffer that was never opened from a file saves to

   Buffer_File : SU.Unbounded_String := SU.Null_Unbounded_String;
   --  The file the buffer saves to; empty, the buffer holds no file and
   --  saves to Default_File (the spec's The document)

   Window_Title : constant String := "Editor";

   Quit_Requested : Boolean := False;

   --  View -------------------------------------------------------------------

   Win         : Gtk.Window.Gtk_Window;
   Root_Box    : Gtk.Box.Gtk_Box;
   Menu_Bar    : Gtk.Popover_Menu_Bar.Gtk_Popover_Menu_Bar;
   Text_View   : Gtk.Text_View.Gtk_Text_View;
   Buffer      : Gtk.Text_Buffer.Gtk_Text_Buffer;
   Status_Bar  : Gtk.Frame.Gtk_Frame;
   Status_Label : Gtk.Label.Gtk_Label;

   Go_Dialog    : Gtk.Dialog.Gtk_Dialog;
   Go_Entry     : Gtk.GEntry.Gtk_Entry;
   Open_Dialog  : Gtk.Dialog.Gtk_Dialog;
   Open_Entry   : Gtk.GEntry.Gtk_Entry;
   About_Dialog : Gtk.Dialog.Gtk_Dialog;

   Go_Open    : Boolean := False;
   Open_Open  : Boolean := False;
   About_Open : Boolean := False;
   --  Which dialog holds the focus: a window accelerator is suspended
   --  while one is open (the spec's Accelerators)

   --  The items of the bar and the menus they open, in model order. GTK
   --  builds the bar from the model as three internal item widgets, each
   --  holding the Gtk.Popover_Menu of its menu; the application reaches
   --  them to name them and to open a menu itself (F1, and the AT-SPI
   --  press of a menu).
   --
   --  The items are not Gtk.Menu_Button instances — measured: GTK 4.24
   --  creates a private GtkPopoverMenuBarItem, reachable only as a
   --  Gtk.Widget, whose accessible role is the menu item one.

   Menu_Count : constant := 3;
   --  File, Navigate, Help

   subtype Menu_Range is Positive range 1 .. Menu_Count;

   type Name_Array is array (Menu_Range) of SU.Unbounded_String;

   Menu_Names : constant Name_Array :=
     [1 => SU.To_Unbounded_String ("File"),
      2 => SU.To_Unbounded_String ("Navigate"),
      3 => SU.To_Unbounded_String ("Help")];
   --  The menus' names, the spec's widget naming contract

   function Menu_Name (Index : Menu_Range) return String is
     (SU.To_String (Menu_Names (Index)));

   type Item_Array is array (Menu_Range) of Gtk.Widget.Gtk_Widget;

   Menu_Items : Item_Array := [others => null];
   --  The item widget of each menu: the widget a scenario presses to open
   --  that menu (it carries the "press" action over AT-SPI), and what
   --  holds the focus when the bar is navigated

   type Popover_Array is array (Menu_Range) of Gtk.Popover.Gtk_Popover;

   Menu_Pops : Popover_Array := [others => null];
   --  The menu each item opens, its drop-down

   --  Helpers ----------------------------------------------------------------

   function Img (N : Glib.Gint) return String is
     (Ada.Strings.Fixed.Trim (Glib.Gint'Image (N), Ada.Strings.Left));
   --  A number without its leading space, the way the status bar and the
   --  scenarios spell it

   function Target_File return String is
     (if SU.Length (Buffer_File) = 0
      then Default_File
      else SU.To_String (Buffer_File));
   --  The file the buffer saves to, and the name the status bar shows

   function Any_Dialog_Open return Boolean is
     (Go_Open or else Open_Open or else About_Open);

   procedure Focus
     (Wg : not null access Gtk.Widget.Gtk_Widget_Record'Class) is
      Ignored : constant Boolean := Wg.Grab_Focus;
      pragma Unreferenced (Ignored);
   begin
      null;
   end Focus;
   --  A focus request whose refusal has nothing to add: GTK answers
   --  False for a widget that cannot take the focus, and the focus then
   --  stays where it was

   function Buffer_Text return String is
      Start   : Gtk.Text_Iter.Gtk_Text_Iter;
      The_End : Gtk.Text_Iter.Gtk_Text_Iter;
   begin
      Buffer.Get_Start_Iter (Start);
      Buffer.Get_End_Iter (The_End);
      return Buffer.Get_Text (Start, The_End);
   end Buffer_Text;

   --  Accessible names -------------------------------------------------------
   --  GTK 4 does not propagate a widget's visible text as the accessible
   --  name of every control (notably entries and containers), so the
   --  naming contract is set explicitly, with
   --  gtk_accessible_update_property. That C function is variadic; GNAT
   --  accepts to import it with its fixed prefix: the string value, then
   --  the -1 list terminator.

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

   procedure Clear_Labelled_By
     (Wg : not null access Gtk.Widget.Gtk_Widget_Record'Class)
   is
      Relation_Labelled_By : constant Interfaces.C.int := 10;
      --  GTK_ACCESSIBLE_RELATION_LABELLED_BY (enum order checked in
      --  gtkaccessible.h and gtkenums.h).

      procedure G_Accessible_Reset_Relation
        (Self     : System.Address;
         Relation : Interfaces.C.int);
      pragma Import (C, G_Accessible_Reset_Relation,
                        "gtk_accessible_reset_relation");
   begin
      G_Accessible_Reset_Relation (Glib.Object.Get_Object (Wg.all'Access),
                                   Relation_Labelled_By);
   end Clear_Labelled_By;
   --  Drops the labelled-by relation of a widget. The accessible name
   --  GTK computes for a widget is the WAI-ARIA name computation, and
   --  that computation reads the labelled-by relation BEFORE the label
   --  property: a widget that carries a relation pointing at a label
   --  whose own name is empty keeps an empty name, whatever label is
   --  set on it. The popover menu items are that case (cf.
   --  Name_Menu_Items), so their relation goes and their label speaks.

   function Is_A
     (Wg  : not null access Gtk.Widget.Gtk_Widget_Record'Class;
      Typ : Glib.GType) return Boolean
   is
      function G_Type_Check_Instance_Is_A
        (Instance : System.Address;
         G_Type   : Glib.GType) return Glib.Gboolean;
      pragma Import (C, G_Type_Check_Instance_Is_A,
                        "g_type_check_instance_is_a");
   begin
      return G_Type_Check_Instance_Is_A
               (Glib.Object.Get_Object (Wg.all'Access), Typ) /= 0;
   end Is_A;
   --  A widget's type test: the GtkAda binding exposes the type of each
   --  class but not the type of an instance, and the widgets GTK creates
   --  from a menu model are only reachable that way

   --  Status bar -------------------------------------------------------------

   procedure Update_Status is
      Mark : Gtk.Text_Mark.Gtk_Text_Mark;
      Iter : Gtk.Text_Iter.Gtk_Text_Iter;
      Line : Glib.Gint := 0;
      Col  : Glib.Gint := 0;
   begin
      --  The caret is the buffer's insert mark, one-based for the reader
      Mark := Buffer.Get_Insert;
      if Mark /= null then
         Buffer.Get_Iter_At_Mark (Iter, Mark);
         Line := Gtk.Text_Iter.Get_Line (Iter);
         Col  := Gtk.Text_Iter.Get_Line_Offset (Iter);
      end if;
      declare
         Text : constant String :=
                  Target_File
                  & " Ln " & Img (Line + 1) & ", Col " & Img (Col + 1)
                  & (if Buffer.Get_Modified then " modified" else "");
      begin
         Status_Label.Set_Text (Text);
         --  GTK 4 does not propagate a label's visible text as its
         --  accessible name (cf. Set_Accessible_Name): without this,
         --  the status text never reaches the accessibility bus after
         --  the first paint.
         Set_Accessible_Name (Status_Label, Text);
      end;
   end Update_Status;

   procedure Caret_To (Line : Glib.Gint) is
      --  A line past the end of the document goes to the last line, not
      --  refused (the spec's Go to Line)
      Last_Line : constant Glib.Gint := Glib.Gint'Max (Buffer.Get_Line_Count,
                                                       1);
      Target    : constant Glib.Gint :=
                    Glib.Gint'Min (Glib.Gint'Max (Line, 1), Last_Line);
      Iter      : Gtk.Text_Iter.Gtk_Text_Iter;
      Found     : constant Boolean :=
                    Buffer.Get_Iter_At_Line_Offset (Iter, Target - 1, 0);
      pragma Unreferenced (Found);
   begin
      Buffer.Place_Cursor (Iter);
      Text_View.Scroll_Mark_Onscreen (Buffer.Get_Insert);
      Update_Status;
   end Caret_To;

   --  A focus request that must land after the toolkit has finished its
   --  own focus bookkeeping. Closing a popover hands the focus back to
   --  the widget that opened it, and a dialog only takes the focus once
   --  it is mapped: a Grab_Focus issued from the closed handler, or
   --  right after Present, is overridden a frame later, and the focus
   --  assertion of G030 then reads the wrong widget. The request is
   --  therefore deferred to the next idle.

   package Deferred_Focus is new Glib.Main.Generic_Sources
     (Data_Type => Gtk.Widget.Gtk_Widget);

   function Grab_When_Idle (Wg : Gtk.Widget.Gtk_Widget) return Boolean is
      Ignored : constant Boolean := Wg.Grab_Focus;
      pragma Unreferenced (Ignored);
   begin
      return False;  --  one shot: the source removes itself
   end Grab_When_Idle;

   procedure Focus_Later
     (Wg : not null access Gtk.Widget.Gtk_Widget_Record'Class)
   is
      Ignored : constant Glib.Main.G_Source_Id :=
                  Deferred_Focus.Idle_Add
                    (Grab_When_Idle'Access, Gtk.Widget.Gtk_Widget (Wg));
      pragma Unreferenced (Ignored);
   begin
      null;
   end Focus_Later;

   procedure Focus_Text is
   begin
      Focus_Later (Text_View);
   end Focus_Text;
   --  The initial focus of the application, on the document field (the
   --  spec's The focus). The menus and the dialogs follow the toolkit's
   --  own conventions and request no focus of their own.

   --  Buffer signals ---------------------------------------------------------

   procedure On_Buffer_Changed
     (Self : access Gtk.Text_Buffer.Gtk_Text_Buffer_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      Update_Status;
   end On_Buffer_Changed;

   procedure On_Mark_Set
     (Self     : access Gtk.Text_Buffer.Gtk_Text_Buffer_Record'Class;
      Location : Gtk.Text_Iter.Gtk_Text_Iter;
      Mark     : not null access Gtk.Text_Mark.Gtk_Text_Mark_Record'Class)
   is
      pragma Unreferenced (Self, Location, Mark);
   begin
      --  Typing, an arrow key and a click all move the insert mark, and
      --  the status bar is the only place the caret is displayed
      Update_Status;
   end On_Mark_Set;

   --  The document -----------------------------------------------------------

   procedure New_Document is
   begin
      Buffer_File := SU.Null_Unbounded_String;
      Buffer.Set_Text ("");
      Buffer.Set_Modified (False);
      Caret_To (1);
      Update_Status;
   end New_Document;
   --  The buffer emptied and detached: the next save writes
   --  Default_File again (the spec's The document). The focus is not
   --  moved: New is an action, not a focus change.

   procedure Save_Document is
      use Ada.Text_IO;
      File : File_Type;
   begin
      begin
         Create (File, Out_File, Target_File);
         Put (File, Buffer_Text);
         Close (File);
         Buffer.Set_Modified (False);
      exception
         when others =>
            --  A save that failed leaves the buffer modified, and the
            --  status bar keeps saying so
            if Is_Open (File) then
               Close (File);
            end if;
      end;
      Update_Status;
   end Save_Document;

   procedure Open_Document (Name : String) is
      use Ada.Text_IO;
      File  : File_Type;
      Text  : SU.Unbounded_String := SU.Null_Unbounded_String;
      Line  : String (1 .. 4096);
      Len   : Natural;
      First : Boolean := True;
   begin
      if not Ada.Directories.Exists (Name) then
         --  A file that is not there opens nothing: the dialog stays
         --  open, the document untouched
         return;
      end if;

      begin
         Open (File, In_File, Name);
         while not End_Of_File (File) loop
            Get_Line (File, Line, Len);
            if not First then
               SU.Append (Text, String'(1 => Latin.LF));
            end if;
            SU.Append (Text, Line (Line'First .. Len));
            First := False;
         end loop;
         Close (File);
      exception
         when others =>
            --  A file that cannot be read opens nothing: the dialog
            --  stays open, the document untouched
            if Is_Open (File) then
               Close (File);
            end if;
            return;
      end;

      Buffer_File := SU.To_Unbounded_String (Name);
      Buffer.Set_Text (SU.To_String (Text));
      Buffer.Set_Modified (False);
      Caret_To (1);
      Update_Status;
   end Open_Document;
   --  The buffer replaced by the file's content, the caret at Ln 1, Col 1
   --  and the buffer then saving to that file (the spec's The document)

   --  The dialogs ------------------------------------------------------------
   --  A dialog takes the focus when it opens and GTK returns it to
   --  what had it when the dialog is destroyed: no focus is requested
   --  here, the native restore is kept.

   procedure Hide_Go_To is
   begin
      Go_Open := False;
      Go_Dialog.Destroy;
   end Hide_Go_To;

   procedure Hide_Open is
   begin
      Open_Open := False;
      Open_Dialog.Destroy;
   end Hide_Open;

   procedure Hide_About is
   begin
      About_Open := False;
      About_Dialog.Destroy;
   end Hide_About;

   procedure Validate_Go_To is
      Text : constant String :=
               Ada.Strings.Fixed.Trim (Go_Entry.Get_Text, Ada.Strings.Both);
      Line : Glib.Gint;
   begin
      --  Anything that is not a number keeps the dialog open and the
      --  document untouched
      begin
         Line := Glib.Gint'Value (Text);
      exception
         when Constraint_Error =>
            return;
      end;
      Go_Open := False;
      Go_Dialog.Destroy;
      Caret_To (Line);
   end Validate_Go_To;

   procedure Validate_Open is
      Name : constant String :=
               Ada.Strings.Fixed.Trim (Open_Entry.Get_Text, Ada.Strings.Both);
   begin
      if not Ada.Directories.Exists (Name) then
         --  The dialog stays open, the document untouched
         return;
      end if;
      Open_Document (Name);
      Open_Open := False;
      Open_Dialog.Destroy;
   end Validate_Open;

   --  Defined below, after the Show_* procedures that call them.
   function Build_Go_Dialog return Gtk.Dialog.Gtk_Dialog;
   function Build_Open_Dialog return Gtk.Dialog.Gtk_Dialog;
   function Build_About_Dialog return Gtk.Dialog.Gtk_Dialog;

   procedure Show_Go_To is
   begin
      --  The dialog is built on each opening and destroyed on
      --  dismissal: reusing one across show/hide cycles overflowed
      --  the stack on the second About (measured).
      Go_Dialog := Build_Go_Dialog;
      Go_Entry.Set_Text ("");
      Go_Open := True;
      Go_Dialog.Present;
      Focus_Later (Go_Entry);
   end Show_Go_To;

   procedure Show_Open is
   begin
      Open_Dialog := Build_Open_Dialog;
      Open_Entry.Set_Text ("");
      Open_Open := True;
      Open_Dialog.Present;
      Focus_Later (Open_Entry);
   end Show_Open;

   procedure Show_About is
   begin
      About_Dialog := Build_About_Dialog;
      About_Open := True;
      About_Dialog.Present;
   end Show_About;

   --  Dialog signals ---------------------------------------------------------

   procedure On_Go_Response
     (Self     : access Gtk.Dialog.Gtk_Dialog_Record'Class;
      Response : Gtk.Dialog.Gtk_Response_Type)
   is
      pragma Unreferenced (Self);
   begin
      if Response = Gtk.Dialog.Gtk_Response_OK then
         Validate_Go_To;
      else
         Hide_Go_To;
      end if;
   end On_Go_Response;

   procedure On_Open_Response
     (Self     : access Gtk.Dialog.Gtk_Dialog_Record'Class;
      Response : Gtk.Dialog.Gtk_Response_Type)
   is
      pragma Unreferenced (Self);
   begin
      if Response = Gtk.Dialog.Gtk_Response_OK then
         Validate_Open;
      else
         Hide_Open;
      end if;
   end On_Open_Response;

   procedure On_About_Response
     (Self     : access Gtk.Dialog.Gtk_Dialog_Record'Class;
      Response : Gtk.Dialog.Gtk_Response_Type)
   is
      pragma Unreferenced (Self, Response);
   begin
      Hide_About;
   end On_About_Response;

   procedure On_Go_Activate
     (Self : access Gtk.GEntry.Gtk_Entry_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      --  Enter in the field validates, as the Go button does
      Validate_Go_To;
   end On_Go_Activate;

   procedure On_Open_Activate
     (Self : access Gtk.GEntry.Gtk_Entry_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      Validate_Open;
   end On_Open_Activate;

   procedure On_Go_Submit
     (Self      : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant);
   procedure On_Open_Submit
     (Self      : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant);

   procedure On_Go_Submit
     (Self      : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Self, Parameter);
   begin
      Validate_Go_To;
   end On_Go_Submit;

   procedure On_Open_Submit
     (Self      : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Self, Parameter);
   begin
      Validate_Open;
   end On_Open_Submit;

   --  Menus ------------------------------------------------------------------

   function Gtk_Widget_Activate (Obj : System.Address) return Glib.Gboolean;
   pragma Import (C, Gtk_Widget_Activate, "gtk_widget_activate");
   --  The binding does not expose gtk_widget_activate, and it is what a
   --  press of a bar item does: it opens that item's menu, the bar's own
   --  state following. Measured on the pinned GTK, it returns True and
   --  the popover becomes visible.

   procedure Activate_Menu (Index : Menu_Range) is
   begin
      --  A press of the menu: that item activated, which opens its
      --  drop-down. The toolkit hands the focus to the drop-down's
      --  first item when it opens (measured on the pinned GTK); no
      --  focus is requested here, the native behavior is kept.
      declare
         Ignored : constant Boolean :=
                     Gtk_Widget_Activate
                       (Glib.Object.Get_Object
                          (Menu_Items (Index).all'Access)) /= 0;
         pragma Unreferenced (Ignored);
      begin
         null;
      end;
   end Activate_Menu;

   procedure On_Press_Menu
     (Self      : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Parameter);
      Name : constant String := Glib.Simple_Action.Get_Name (Self);
   begin
      --  One handler for the three menus, told apart by the action name:
      --  the actions are what a press of a bar item reaches over AT-SPI,
      --  the item itself carrying none of its own
      if Name = "press-1" then
         Activate_Menu (1);
      elsif Name = "press-2" then
         Activate_Menu (2);
      elsif Name = "press-3" then
         Activate_Menu (3);
      end if;
   end On_Press_Menu;

   procedure Add_Press_Action (Index : Menu_Range) is
      No_Param : constant Glib.Variant.Gvariant_Type := null;
      Action   : Glib.Simple_Action.Gsimple_Action;
      Group    : Glib.Simple_Action_Group.Gsimple_Action_Group;
   begin
      Glib.Simple_Action.G_New
        (Action, "press-" & Img (Glib.Gint (Index)), No_Param);
      Action.On_Activate (On_Press_Menu'Unrestricted_Access);
      Glib.Simple_Action_Group.G_New (Group);
      Group.Add_Action
        (Glib.Simple_Action.Implements_Gaction.To_Interface (Action));
      Gtk.Widget.Insert_Action_Group
        (Menu_Items (Index),
         "menu",
         Glib.Simple_Action_Group.Implements_Gaction_Group.To_Interface
           (Group));
   end Add_Press_Action;

   procedure Name_Menu_Items (Index : Menu_Range) is
      --  GTK builds the widgets of a popover menu from the model and
      --  gives its items no accessible name: measured on the pinned GTK
      --  4.24, the items of an opened File menu report an empty name, so
      --  a scenario could neither read nor press them. The item widgets
      --  are private (GtkModelButton instances, not reachable from the
      --  binding), and each holds the label of its model entry as a
      --  child widget: an item is named after the label it displays,
      --  read here rather than copied from the model, so that the name
      --  and what the user sees cannot drift. The content of a menu
      --  exists as soon as the bar is built from the model, closed or
      --  not, so the naming is done once, at construction.
      --
      --  GTK names those items through a labelled-by relation instead
      --  of a label, and the relation wins over the label in the name
      --  computation while the label it points at has no name of its
      --  own: measured, setting the label alone leaves the item name
      --  empty. The relation is therefore dropped, and the label set.

      procedure Name_Item
        (Wg : not null access Gtk.Widget.Gtk_Widget_Record'Class) is
         Child : Gtk.Widget.Gtk_Widget := Wg.Get_First_Child;
         Done  : Boolean := False;
      begin
         while Child /= null and then not Done loop
            if Is_A (Child, Gtk.Label.Get_Type) then
               declare
                  Text : constant String :=
                    Gtk.Label.Gtk_Label (Child).Get_Text;
               begin
                  --  The first label is the one of the model entry; a
                  --  second one, when the entry carries an accelerator,
                  --  holds the accelerator text ("Ctrl+N"), which is not
                  --  the item's name (the document's naming contract)
                  if Text /= "" then
                     Clear_Labelled_By (Wg);
                     Set_Accessible_Name (Wg, Text);
                     Done := True;
                  end if;
               end;
            end if;
            Child := Child.Get_Next_Sibling;
         end loop;
      end Name_Item;

      procedure Name_Items
        (Wg : not null access Gtk.Widget.Gtk_Widget_Record'Class) is
         Child : Gtk.Widget.Gtk_Widget := Wg.Get_First_Child;
      begin
         while Child /= null loop
            Name_Item (Child);
            Name_Items (Child);
            Child := Child.Get_Next_Sibling;
         end loop;
      end Name_Items;
   begin
      if Menu_Pops (Index) /= null then
         Name_Items (Menu_Pops (Index));
      end if;
   end Name_Menu_Items;

   procedure Collect_Menus is
      --  The bar's children are its menus, in model order
      Item : Gtk.Widget.Gtk_Widget := Menu_Bar.Get_First_Child;

      procedure Find_Popover
        (Index : Menu_Range;
         Wg    : not null access Gtk.Widget.Gtk_Widget_Record'Class) is
         Child : Gtk.Widget.Gtk_Widget := Wg.Get_First_Child;
      begin
         while Child /= null loop
            if Menu_Pops (Index) = null
              and then Is_A (Child, Gtk.Popover.Get_Type)
            then
               Menu_Pops (Index) := Gtk.Popover.Gtk_Popover (Child);
               --  The name the contract gives the menu, on the node of
               --  role menu GTK creates for the drop-down
               Set_Accessible_Name (Menu_Pops (Index),
                                    Menu_Name (Index));
            end if;
            Find_Popover (Index, Child);
            Child := Child.Get_Next_Sibling;
         end loop;
      end Find_Popover;

      Index : Menu_Range := Menu_Range'First;
   begin
      while Item /= null loop
         Menu_Items (Index) := Item;
         Set_Accessible_Name (Item, Menu_Name (Index));
         Find_Popover (Index, Item);
         if Menu_Pops (Index) /= null then
            Add_Press_Action (Index);
            Name_Menu_Items (Index);
         end if;
         --  Three menus and no more: the bar is built from the model
         exit when Index = Menu_Range'Last;
         Index := Index + 1;
         Item := Item.Get_Next_Sibling;
      end loop;
   end Collect_Menus;

   --  The window shortcuts ---------------------------------------------------

   function On_F10
     (Widget : Gtk.Widget.Gtk_Widget;
      Args   : Glib.Variant.Gvariant) return Glib.Gboolean
   is
      pragma Unreferenced (Widget, Args);
      Focused : Boolean;
   begin
      if Any_Dialog_Open then
         return 0;
      end if;
      --  The bar itself cannot take the focus (measured: Grab_Focus
      --  answers False on a Gtk.Popover_Menu_Bar): its first item does,
      --  which is the toolkit convention — the bar highlights its first
      --  menu and the arrows then walk the bar.
      Focused := Menu_Bar.Child_Focus (Dir_Tab_Forward);
      if not Focused then
         Focused := Menu_Bar.Grab_Focus;
      end if;
      return 1;
   end On_F10;

   function On_F1
     (Widget : Gtk.Widget.Gtk_Widget;
      Args   : Glib.Variant.Gvariant) return Glib.Gboolean
   is
      pragma Unreferenced (Widget, Args);
   begin
      if Any_Dialog_Open then
         return 0;
      end if;
      --  The Help menu opened as if its bar entry had been pressed: the
      --  toolkit hands the focus to the menu's first item. It is the
      --  third menu of the bar, in model order
      if Menu_Items (3) /= null then
         Activate_Menu (3);
      end if;
      return 1;
   end On_F1;

   procedure Add_Shortcut
     (Controller : not null access
        Gtk.Shortcut_Controller.Gtk_Shortcut_Controller_Record'Class;
      Trigger    : String;
      Action     : not null access
        Gtk.Shortcut_Action.Gtk_Shortcut_Action_Record'Class)
   is
      Short : Gtk.Shortcut.Gtk_Shortcut;
      Trigg : Gtk.Shortcut_Trigger.Gtk_Shortcut_Trigger;
   begin
      Gtk.Shortcut_Trigger.Gtk_New (Trigg, Trigger);
      Gtk.Shortcut.Gtk_New (Short, Trigg, Action);
      Controller.Add_Shortcut (Short);
   end Add_Shortcut;

   procedure Add_Action_Shortcut
     (Controller : not null access
        Gtk.Shortcut_Controller.Gtk_Shortcut_Controller_Record'Class;
      Trigger    : String;
      Detailed   : String)
   is
      Action : Gtk.Shortcut_Action.Gtk_Shortcut_Action;
   begin
      Gtk.Shortcut_Action.Gtk_New (Action, Detailed);
      Add_Shortcut (Controller, Trigger, Action);
   end Add_Action_Shortcut;

   procedure Add_Callback_Shortcut
     (Controller : not null access
        Gtk.Shortcut_Controller.Gtk_Shortcut_Controller_Record'Class;
      Trigger    : String;
      Callback   : Gtk.Callback_Action.Shortcut_Func)
   is
      Action : Gtk.Callback_Action.Gtk_Callback_Action;
   begin
      Gtk.Callback_Action.Gtk_New (Action, Callback);
      Add_Shortcut (Controller, Trigger, Action);
   end Add_Callback_Shortcut;

   --  Actions ----------------------------------------------------------------
   --  The window's action group: what the menu items and the accelerators
   --  activate, one handler per action

   procedure On_New_Action
     (Self      : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Self, Parameter);
   begin
      New_Document;
   end On_New_Action;

   procedure On_Open_Action
     (Self      : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Self, Parameter);
   begin
      Show_Open;
   end On_Open_Action;

   procedure On_Save_Action
     (Self      : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Self, Parameter);
   begin
      Save_Document;
   end On_Save_Action;

   procedure On_Quit_Action
     (Self      : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Self, Parameter);
   begin
      Quit_Requested := True;
      Win.Close;
   end On_Quit_Action;

   procedure On_Goto_Action
     (Self      : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Self, Parameter);
   begin
      Show_Go_To;
   end On_Goto_Action;

   procedure On_About_Action
     (Self      : access Glib.Simple_Action.Gsimple_Action_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Self, Parameter);
   begin
      Show_About;
   end On_About_Action;

   --  Window and quit --------------------------------------------------------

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

   --  Construction helpers ---------------------------------------------------

   procedure Add_Menu_Action
     (Group  : not null access
        Glib.Simple_Action_Group.Gsimple_Action_Group_Record'Class;
      Name   : String;
      Handler : Glib.Simple_Action.Cb_Gsimple_Action_Gvariant_Or_Null_Void)
   is
      --  The actions take no parameter: a null variant type, as in the
      --  other GTK 4 witnesses
      No_Param : constant Glib.Variant.Gvariant_Type := null;
      Action   : Glib.Simple_Action.Gsimple_Action;
   begin
      Glib.Simple_Action.G_New (Action, Name, No_Param);
      Action.On_Activate (Handler);
      Group.Add_Action
        (Glib.Simple_Action.Implements_Gaction.To_Interface (Action));
   end Add_Menu_Action;

   procedure Add_Submit_Action
     (Box     : not null access Gtk.Widget.Gtk_Widget_Record'Class;
      Group   : not null access
        Glib.Simple_Action_Group.Gsimple_Action_Group_Record'Class;
      Handler : Glib.Simple_Action.Cb_Gsimple_Action_Gvariant_Or_Null_Void;
      Key     : String)
   is
      No_Param : constant Glib.Variant.Gvariant_Type := null;
      Action   : Glib.Simple_Action.Gsimple_Action;
   begin
      Glib.Simple_Action.G_New (Action, "submit", No_Param);
      Action.On_Activate (Handler);
      Group.Add_Action
        (Glib.Simple_Action.Implements_Gaction.To_Interface (Action));
      Box.Insert_Action_Group
        (Key,
         Glib.Simple_Action_Group.Implements_Gaction_Group.To_Interface
           (Group));
   end Add_Submit_Action;

   function Build_Menu_Bar return Gtk.Popover_Menu_Bar.Gtk_Popover_Menu_Bar is
      Bar_Model : Glib.Menu.Gmenu;
      File_Menu : Glib.Menu.Gmenu;
      Nav_Menu  : Glib.Menu.Gmenu;
      Help_Menu : Glib.Menu.Gmenu;
   begin
      --  The items name their detailed action, "win.new" and so on: the
      --  window's action group resolves the prefix
      Glib.Menu.G_New (File_Menu);
      Glib.Menu.Append (File_Menu, "New", "win.new");
      Glib.Menu.Append (File_Menu, "Open...", "win.open");
      Glib.Menu.Append (File_Menu, "Save", "win.save");
      Glib.Menu.Append (File_Menu, "Quit", "win.quit");

      Glib.Menu.G_New (Nav_Menu);
      Glib.Menu.Append (Nav_Menu, "Go to Line...", "win.goto");

      Glib.Menu.G_New (Help_Menu);
      Glib.Menu.Append (Help_Menu, "About", "win.about");

      Glib.Menu.G_New (Bar_Model);
      Glib.Menu.Append_Submenu (Bar_Model, "File", File_Menu);
      Glib.Menu.Append_Submenu (Bar_Model, "Navigate", Nav_Menu);
      Glib.Menu.Append_Submenu (Bar_Model, "Help", Help_Menu);

      return Gtk.Popover_Menu_Bar.Gtk_Popover_Menu_Bar_New_From_Model
               (Bar_Model);
   end Build_Menu_Bar;

   function Build_Go_Dialog return Gtk.Dialog.Gtk_Dialog is
      Dlg : Gtk.Dialog.Gtk_Dialog;
      Box : Gtk.Box.Gtk_Box;
   begin
      Gtk.Dialog.Gtk_New
        (Dlg,
         "Go to Line",
         Win,
         Gtk.Dialog.Dialog_Modal
         or Gtk.Dialog.Dialog_Destroy_With_Parent);
      Dlg.Set_Default_Size (320, 120);
      Set_Accessible_Name (Dlg, "Go to Line");

      Box := Dlg.Get_Content_Area;
      Gtk.GEntry.Gtk_New (Go_Entry);
      Set_Accessible_Name (Go_Entry, "Line number");
      Go_Entry.Set_Name ("line-number");
      Box.Append (Go_Entry);

      declare
        Go_Button     : Gtk.Widget.Gtk_Widget;
        Cancel_Button : Gtk.Widget.Gtk_Widget;
        Group : Glib.Simple_Action_Group.Gsimple_Action_Group;
      begin
        Go_Button := Dlg.Add_Button ("Go", Gtk.Dialog.Gtk_Response_OK);
        Set_Accessible_Name (Go_Button, "Go");
        Cancel_Button :=
          Dlg.Add_Button ("Cancel", Gtk.Dialog.Gtk_Response_Cancel);
        Set_Accessible_Name (Cancel_Button, "Cancel");
        Dlg.Set_Default_Response (Gtk.Dialog.Gtk_Response_OK);

        --  Enter in the field, as the AT-SPI bridge commits it: the
        --  action of the box holding the field
        Glib.Simple_Action_Group.G_New (Group);
        Add_Submit_Action (Box, Group, On_Go_Submit'Unrestricted_Access,
                           "entry");
      end;

      Go_Entry.On_Activate (On_Go_Activate'Unrestricted_Access);
      Dlg.On_Response (On_Go_Response'Unrestricted_Access);
      return Dlg;
   end Build_Go_Dialog;

   function Build_Open_Dialog return Gtk.Dialog.Gtk_Dialog is
      Dlg : Gtk.Dialog.Gtk_Dialog;
      Box : Gtk.Box.Gtk_Box;
   begin
      Gtk.Dialog.Gtk_New
        (Dlg,
         "Open File",
         Win,
         Gtk.Dialog.Dialog_Modal
         or Gtk.Dialog.Dialog_Destroy_With_Parent);
      Dlg.Set_Default_Size (420, 120);
      Set_Accessible_Name (Dlg, "Open File");

      Box := Dlg.Get_Content_Area;
      Gtk.GEntry.Gtk_New (Open_Entry);
      Set_Accessible_Name (Open_Entry, "File name");
      Open_Entry.Set_Name ("file-name");
      Box.Append (Open_Entry);

      declare
        Open_Button   : Gtk.Widget.Gtk_Widget;
        Cancel_Button : Gtk.Widget.Gtk_Widget;
        Group : Glib.Simple_Action_Group.Gsimple_Action_Group;
      begin
        Open_Button := Dlg.Add_Button ("Open", Gtk.Dialog.Gtk_Response_OK);
        Set_Accessible_Name (Open_Button, "Open");
        Cancel_Button :=
          Dlg.Add_Button ("Cancel", Gtk.Dialog.Gtk_Response_Cancel);
        Set_Accessible_Name (Cancel_Button, "Cancel");
        Dlg.Set_Default_Response (Gtk.Dialog.Gtk_Response_OK);

        Glib.Simple_Action_Group.G_New (Group);
        Add_Submit_Action (Box, Group, On_Open_Submit'Unrestricted_Access,
                           "entry");
      end;

      Open_Entry.On_Activate (On_Open_Activate'Unrestricted_Access);
      Dlg.On_Response (On_Open_Response'Unrestricted_Access);
      return Dlg;
   end Build_Open_Dialog;

   function Build_About_Dialog return Gtk.Dialog.Gtk_Dialog is
      Dlg    : Gtk.Dialog.Gtk_Dialog;
      Label  : Gtk.Label.Gtk_Label;
      Button : Gtk.Widget.Gtk_Widget;
   begin
      --  No scenario asserts the About content: it carries the
      --  application name, and closes on its dismissal control or on
      --  Escape (the dialog's own close binding)
      Gtk.Dialog.Gtk_New
        (Dlg,
         "About",
         Win,
         Gtk.Dialog.Dialog_Modal
         or Gtk.Dialog.Dialog_Destroy_With_Parent);
      Dlg.Set_Default_Size (300, 120);
      Set_Accessible_Name (Dlg, "About");

      Gtk.Label.Gtk_New (Label, Window_Title);
      Dlg.Get_Content_Area.Append (Label);

      Button := Dlg.Add_Button ("Close", Gtk.Dialog.Gtk_Response_Close);
      Set_Accessible_Name (Button, "Close");
      Dlg.Set_Default_Response (Gtk.Dialog.Gtk_Response_Close);

      Dlg.On_Response (On_About_Response'Unrestricted_Access);
      return Dlg;
   end Build_About_Dialog;

   Group       : Glib.Simple_Action_Group.Gsimple_Action_Group;
   Controller  : Gtk.Shortcut_Controller.Gtk_Shortcut_Controller;
   Scroll      : Gtk.Scrolled_Window.Gtk_Scrolled_Window;

begin
   Gtk.Main.Init;

   --  The window, and its three bands: the menu bar, the document, the
   --  status bar ---------------------------------------------------------
   Gtk.Window.Gtk_New (Win);
   Win.Set_Title (Window_Title);
   Set_Accessible_Name (Win, Window_Title);
   Win.Set_Default_Size (720, 480);

   Gtk.Box.Gtk_New (Root_Box, Orientation_Vertical, 0);
   Win.Set_Child (Root_Box);

   Menu_Bar := Build_Menu_Bar;
   Set_Accessible_Name (Menu_Bar, "Main menu");
   Root_Box.Append (Menu_Bar);

   Gtk.Scrolled_Window.Gtk_New (Scroll);
   Scroll.Set_Policy (Policy_Automatic, Policy_Automatic);
   Scroll.Set_Vexpand (True);
   Root_Box.Append (Scroll);

   Gtk.Text_Buffer.Gtk_New (Buffer);
   Gtk.Text_View.Gtk_New (Text_View);
   Text_View.Set_Buffer (Buffer);
   Text_View.Set_Editable (True);
   Text_View.Set_Wrap_Mode (Wrap_Word_Char);
   Text_View.Set_Monospace (True);
   Text_View.Set_Left_Margin (6);
   Text_View.Set_Top_Margin (4);
   Set_Accessible_Name (Text_View, "Text");
   Text_View.Set_Name ("text");
   Scroll.Set_Child (Text_View);

   Gtk.Frame.Gtk_New (Status_Bar);
   Status_Bar.Set_Vexpand (False);
   Status_Bar.Set_Name ("status");
   Root_Box.Append (Status_Bar);

   Gtk.Label.Gtk_New (Status_Label, "");
   Status_Label.Set_Xalign (0.0);
   Status_Label.Set_Hexpand (True);
   Status_Bar.Set_Child (Status_Label);
   --  The accessible name goes last, once the bar holds its label:
   --  setting it before the child was in place left the container
   --  unnamed on the accessibility bus (measured), and the bar is
   --  what the `Status` status step resolves.
   Set_Accessible_Name (Status_Bar, "Status");

   Buffer.On_Changed (On_Buffer_Changed'Unrestricted_Access);
   Buffer.On_Mark_Set (On_Mark_Set'Unrestricted_Access);

   --  The window's action group: the menu items and the accelerators
   --  address these actions, and run the same handlers ------------------
   Glib.Simple_Action_Group.G_New (Group);
   Add_Menu_Action (Group, "new", On_New_Action'Unrestricted_Access);
   Add_Menu_Action (Group, "open", On_Open_Action'Unrestricted_Access);
   Add_Menu_Action (Group, "save", On_Save_Action'Unrestricted_Access);
   Add_Menu_Action (Group, "quit", On_Quit_Action'Unrestricted_Access);
   Add_Menu_Action (Group, "goto", On_Goto_Action'Unrestricted_Access);
   Add_Menu_Action (Group, "about", On_About_Action'Unrestricted_Access);
   Win.Insert_Action_Group
     ("win",
      Glib.Simple_Action_Group.Implements_Gaction_Group.To_Interface
        (Group));

   --  The window accelerators: a shortcut controller of the window, with
   --  the managed scope — activated wherever the focus is in the main
   --  window, never while a dialog holds it, the dialog being a toplevel
   --  of its own. Not a Gtk.Application accelerator, which fires from a
   --  dialog too (the spec's Accelerators).
   Gtk.Shortcut_Controller.Gtk_New (Controller);
   Controller.Set_Scope (Gtk.Shortcut_Controller.Managed);
   Win.Add_Controller
     (Gtk.Event_Controller.Gtk_Event_Controller (Controller));

   Add_Action_Shortcut (Controller, "<Control>n", "action(win.new)");
   Add_Action_Shortcut (Controller, "<Control>o", "action(win.open)");
   Add_Action_Shortcut (Controller, "<Control>s", "action(win.save)");
   Add_Action_Shortcut (Controller, "<Control>g", "action(win.goto)");
   Add_Callback_Shortcut
     (Controller, "F10", On_F10'Unrestricted_Access);
   Add_Callback_Shortcut (Controller, "F1", On_F1'Unrestricted_Access);

   Win.On_Close_Request (On_Close_Request'Unrestricted_Access);
   Win.On_Destroy (On_Window_Destroy'Unrestricted_Access);

   Update_Status;
   Win.Set_Visible (True);
   Win.Present;

   --  The bar items GTK built from the model: their popovers and their
   --  naming
   Collect_Menus;

   Focus_Text;

   --  The event loop: one iteration blocks until a source is ready, then
   --  dispatches the ready sources of the highest priority. GTK 4 has no
   --  gtk_main any more, and GTK 4 applications do not have to be a
   --  GtkApplication: this is the plain main context loop. It must not be
   --  paced by a sleep — the accessibility bus, the toolkit and the
   --  deferred text changes of the AT-SPI bridge then queue up.
   while not Quit_Requested loop
      declare
         Dispatched : constant Boolean :=
           Glib.Main.Main_Context_Iteration (May_Block => True);
         pragma Unreferenced (Dispatched);
      begin
         null;
      end;
   end loop;

end Editor;
