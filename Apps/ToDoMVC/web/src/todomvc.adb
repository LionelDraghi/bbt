-----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-----------------------------------------------------------------------------
--  Web implementation of the ToDoMVC witness app (cf. the behavior
--  spec in Apps/ToDoMVC/ToDoMVC.md), symmetric to the GTK 4 and Adi2
--  ones (../gtk4/src/todomvc.adb, ../adi2/src/todomvc.adb): same
--  model, same widget naming contract, same storage format, driven by
--  the webdriver GUI backend instead of AT-SPI or Adi2's bridge.
--
--  The application is a gnoga server: the model lives in this process,
--  the browser page is the spec's "window" (G005: the page and its
--  document), and every connection owns one view of it.
--
--  A view is the page's markup, rendered here and installed in one
--  step: the content of the page root is one HTML string built from
--  the model, and every interaction arrives as one message from the
--  page, carrying its own argument (the todo index, the text a commit
--  is about to apply). The page is then rendered again, from the new
--  model. Nothing is kept between the page and the server but the
--  model: the visible state, the accessible names and the states the
--  scenarios read (disabled, checked, list content) are always those of
--  the last rendering, and a step never observes a half-built page,
--  since a rendering is one command.
--
--  The same markup is also what a browser loads: the server is not
--  attached to a page when the page arrives (gnoga delays the event
--  and hands the connection over afterwards), so the page a browser
--  receives is written from the model as well, in the html/ directory
--  the boot page runs before its load event (cf. html/boot.html). An
--  observer therefore reads the application's state as soon as the
--  document exists, even on the very first script it runs, and the
--  connect step only attaches to that page and renders it again.
--
--  Widget naming contract (cf. the spec's widget table): role and
--  accessible name are in the markup, so that scenarios resolve every
--  control by role + accessible name:
--
--    textbox        "New task"                 new todo input
--                                              (placeholder:
--                                              "What needs to be done?")
--    button         "Create"                   todo creation (single)
--    checkbox       "Show Done List"           the Done zone display, a
--                                              two-state control carrying
--                                              its aria-checked state
--                                              (G045), checked on a
--                                              fresh application
--    list           "To do"                    todos still to be done
--    list           "Done"                     completed todos (G080)
--    button         "Complete"                 completion toggle, on the
--                                              selected todo
--    button         "Edit"                     edition trigger, on the
--                                              selected todo
--    button         "Delete"                   delete control, on the
--                                              selected todo
--    textbox        "Edit todo"                edition input, only while
--                                              an edition is open
--    button         "Forget"                   completed purge, under the
--                                              Done list
--
--  Each todo is a listitem named with the todo title: activating one
--  selects the todo, exactly like a click on its title in the GTK app.
--  The selected todo is highlighted, and the unique "Edit", "Delete"
--  and "Complete" buttons apply to it, disabled while the selection is
--  empty; "Forget" is disabled while no todo is completed.
--
--  Layout, as the spec draws it: one window of three horizontal bands —
--  the header (creation line then the Show Done List control), the body
--  (the To do zone on the left with Complete, Edit and Delete under its
--  list, the Done zone on the right with Forget under its list), and
--  the status bar as the last row of the page, spanning its width and
--  carrying the "N items left" counter. The zones are frames carrying
--  their list's name as a title; unchecking Show Done List takes the
--  Done zone away as a whole and leaves the To do zone the whole width.
--
--  Persistence: 'todos.state' in the current directory, with one
--  'U <title>' (undone) or 'D <title>' (done) line per todo, plus a
--  'S on'/'S off' line for the Show Done List state (the same format as
--  the Adi2 implementation). It is written on every model change, so
--  that closing the page never loses an acknowledged change; an edition
--  in progress is never persisted (per spec, a restart discards it).
--
--  Note on editing: the reference app edits on double click and cancels
--  with Escape; the semantic vocabulary has no key events nor double
--  clicks, so the spec's equivalent explicit controls are used instead.
--  Validating the edit input (Enter) and leaving it both commit the
--  edition, as does selecting another todo.
--
--  Lifetime: the server serves pages until the runner ends the process
--  — closing the page does not stop the application (the spec leaves
--  windowless applications out of the close step's scope, cf. G095).
--
--  Port: 8080 by default, overridden by gnoga's own
--  '--gnoga-port=<n>' switch. The serving URL is printed on the error
--  output before serving, so that the backend can find the port.
-----------------------------------------------------------------------------

with Ada.Command_Line;
with Ada.Directories;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with UXStrings;

with Gnoga.Application;
with Gnoga.Application.Multi_Connect;
with Gnoga.Gui.Base;
with Gnoga.Gui.View;
with Gnoga.Gui.Window;
with Gnoga.Server;
with Gnoga.Server.Connection;
with Gnoga.Types;

procedure TodoMvc is

   package SU   renames Ada.Strings.Unbounded;
   package UX   renames UXStrings;
   package Base renames Gnoga.Gui.Base;

   --  Model ------------------------------------------------------------------
   --  One model for the process, exactly like the GTK app's single
   --  window: the pages are views of it.

   Max_Todos : constant := 100;

   type Todo_Array is array (1 .. Max_Todos) of SU.Unbounded_String;
   type Done_Array is array (1 .. Max_Todos) of Boolean;

   Todos     : Todo_Array;
   Done      : Done_Array;
   Last      : Natural := 0;
   --  Number of todos, done ones included, in creation order

   Show_Done : Boolean := True;
   --  Whether the Done zone is displayed; persisted with the todos

   Selected  : Natural := 0;
   --  Index of the todo selected by activating it, 0 when none: the
   --  unique Edit, Delete and Complete controls are disabled then

   Editing   : Natural := 0;
   --  Index of the todo currently in its edit input, 0 when none

   State_File_Name : constant String := "todos.state";

   --  Views ------------------------------------------------------------------
   --  One view per connection: the page's root, and the messages the
   --  page sends back.

   type View_Data_Type;
   type View_Data_Access is access all View_Data_Type;

   type View_Data_Type is new Gnoga.Types.Connection_Data_Type with record
      Conn : Gnoga.Types.Connection_ID := Gnoga.Types.No_Connection;
      Live : Boolean := True;

      Root : Gnoga.Gui.View.View_Type;
      --  The page's root element: its content is the rendering below

      Uid : SU.Unbounded_String := SU.Null_Unbounded_String;
      --  The prefix of the messages this page's controls send: gnoga's
      --  own header, "<element unique id>", which is how a click on a
      --  widget reaches this process (cf. On_View_Message).
   end record;

   Max_Views : constant := 4;
   type Views_Array is array (1 .. Max_Views) of View_Data_Access;
   Views : Views_Array := [others => null];

   --  Serialization ----------------------------------------------------------
   --  gnoga dispatches every page message in its own task: two close
   --  ones (the blur that commits an edition, then the click that
   --  selects another todo) may then run at the same time, and the
   --  model and the renderings would interleave. One message at a time.

   protected Lock is
      entry Seize;
      procedure Release;
   private
      Free : Boolean := True;
   end Lock;

   protected body Lock is
      entry Seize when Free is
      begin
         Free := False;
      end Seize;

      procedure Release is
      begin
         Free := True;
      end Release;
   end Lock;

   --  Helpers -----------------------------------------------------------------

   Q : constant String := """";  --  a double quote, the markup delimiter

   function Trimmed (Text : String) return String is
      First : Natural := Text'First;
      Last  : Natural := Text'Last;
   begin
      while First <= Last and then Text (First) in ' ' | ASCII.HT loop
         First := First + 1;
      end loop;
      while Last >= First and then Text (Last) in ' ' | ASCII.HT loop
         Last := Last - 1;
      end loop;
      return Text (First .. Last);
   end Trimmed;

   function Img (Index : Natural) return String is
      S : constant String := Natural'Image (Index);
   begin
      return S (S'First + 1 .. S'Last);  --  strip the leading blank
   end Img;

   function Title_Of (Index : Natural) return String is
     (SU.To_String (Todos (Index)));

   function Is_Done (Index : Natural) return Boolean is
     (Index in 1 .. Last and then Done (Index));

   function UTF (Text : String) return UX.UXString is (UX.From_UTF_8 (Text));
   function Raw (Text : UX.UXString) return String is (UX.To_UTF_8 (Text));
   --  The gnoga API speaks UXString, the model speaks plain String.

   function Page_File_Name return String is
     (Raw (Gnoga.Server.HTML_Directory) & "state.js");
   --  The page as it is served, before any script runs: the boot page
   --  installs it at parse time (cf. html/boot.html), so that a browser
   --  shows the application's state as soon as the document is loaded,
   --  and no step ever reads a page that is still being built. It sits
   --  in the served html/ directory — gnoga's own, the one the boot
   --  page's script tag names — and is generated on every model
   --  change, like the state file itself.

   --  Markup and messages ------------------------------------------------------

   function Escaped (Text : String) return String;
   --  The markup metacharacters of a title, replaced by their
   --  entities: the title goes into markup and into attribute values

   function Unescaped (Text : String) return String;
   --  The reverse, for the encoded message arguments (the page encodes
   --  them with encodeURIComponent)

   function Escaped (Text : String) return String is
      Result : SU.Unbounded_String := SU.Null_Unbounded_String;
   begin
      for C of Text loop
         case C is
            when '&'    => SU.Append (Result, "&amp;");
            when '<'    => SU.Append (Result, "&lt;");
            when '>'    => SU.Append (Result, "&gt;");
            when '"'    => SU.Append (Result, "&quot;");
            when '''    => SU.Append (Result, "&#39;");
            when others => SU.Append (Result, C);
         end case;
      end loop;
      return SU.To_String (Result);
   end Escaped;

   function Js_Escaped (Text : String) return String;
   --  A whole page as a JavaScript string literal: the backslash and the
   --  quote are the only metacharacters left by the markup, which never
   --  spans lines.

   function Js_Escaped (Text : String) return String is
      Result : SU.Unbounded_String := SU.Null_Unbounded_String;
   begin
      for C of Text loop
         case C is
            when '\'    => SU.Append (Result, "\\");
            when '''    => SU.Append (Result, "\'");
            when others => SU.Append (Result, C);
         end case;
      end loop;
      return SU.To_String (Result);
   end Js_Escaped;

   function Hex_Value (C : Character) return Natural is
     (case C is
        when '0' .. '9' => Character'Pos (C) - Character'Pos ('0'),
        when 'A' .. 'F' => Character'Pos (C) - Character'Pos ('A') + 10,
        when 'a' .. 'f' => Character'Pos (C) - Character'Pos ('a') + 10,
        when others     => 0);

   function Unescaped (Text : String) return String is
      Result : SU.Unbounded_String := SU.Null_Unbounded_String;
      I      : Natural := Text'First;
   begin
      while I <= Text'Last loop
         if Text (I) = '%' and then I + 2 <= Text'Last then
            SU.Append
              (Result,
               Character'Val
                 (Hex_Value (Text (I + 1)) * 16 + Hex_Value (Text (I + 2))));
            I := I + 3;
         else
            SU.Append (Result, Text (I));
            I := I + 1;
         end if;
      end loop;
      return SU.To_String (Result);
   end Unescaped;

   function Call (Event : String) return String is
     ("tdm_send('" & Event & "|')");
   --  The JavaScript a control runs: the message a page sends back is
   --  "<uid>|<event>|<argument>", gnoga's own message format, where the
   --  uid is the page's own (cf. html/boot.html): tdm_send adds it, and
   --  queues the message until the page is attached, since the markup
   --  is written before any connection exists.

   function Call (Event : String; Argument : String) return String is
     ("tdm_send('" & Event & "|'+" & Argument & ")");
   --  The argument is a JavaScript expression the page encodes with
   --  encodeURIComponent, so that no separator, quote or space of a
   --  text ever reaches the protocol.

   function On_Click (Script : String) return String is
     ("onclick=" & Q & Script & Q & " ");
   --  The click of a control lives in the markup, so that a control
   --  rebuilt by a rendering stays live without a binding.

   --  State queries -----------------------------------------------------------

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

   --  Forward declarations ----------------------------------------------------

   procedure Refresh_All;
   procedure Render (D : View_Data_Access);
   procedure Save_Todos;
   procedure Load_Todos;
   procedure Changed;

   --  Model commands ---------------------------------------------------------
   --  They never touch the views nor the storage: the handlers call
   --  Changed once their command is applied.

   function Add (Title : String) return Boolean;
   --  Appends a todo, the title trimmed. Returns False, and appends
   --  nothing, on an empty title and on a title another todo already
   --  carries (a duplicate is refused)

   function Rename
     (Index : Natural; Title : String) return Boolean;
   --  Replaces the title, trimmed. An empty title destroys the todo,
   --  and another todo's title is refused, the previous one kept

   procedure Delete (Index : Natural);
   procedure Toggle (Index : Natural);
   procedure Clear_Completed;

   function Delete_And_Succeed (Index : Natural) return Natural;
   --  Deletes the todo, and returns the index of the todo that followed
   --  it in its own list (done with done, to do with to do), which is
   --  the selection the deletion moves to, or 0 when the deleted todo
   --  was the last of its list

   function Add (Title : String) return Boolean is
      Text : constant String := Trimmed (Title);
   begin
      if Text'Length = 0 or else Last = Max_Todos
        or else Duplicate (Text)
      then
         return False;
      end if;
      Last        := Last + 1;
      Todos (Last) := SU.To_Unbounded_String (Text);
      Done (Last)  := False;
      return True;
   end Add;

   function Rename
     (Index : Natural; Title : String) return Boolean
   is
      Text : constant String := Trimmed (Title);
   begin
      if Index not in 1 .. Last then
         return False;
      end if;
      if Text'Length = 0 then
         --  Committed empty: the todo goes
         Delete (Index);
         return True;
      end if;
      if Duplicate (Text, Ignored => Index) then
         return False;
      end if;
      Todos (Index) := SU.To_Unbounded_String (Text);
      return True;
   end Rename;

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

   --  Persistence -------------------------------------------------------------

   procedure Save_Todos is
      File : Ada.Text_IO.File_Type;
   begin
      --  The display state of the Done zone is persisted like the
      --  todos: an application restarted with the zone collapsed starts
      --  collapsed, so the file exists even with no todo.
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
      File : Ada.Text_IO.File_Type;
      Line : String (1 .. 1024);
      Len  : Natural;
   begin
      if not Ada.Directories.Exists (State_File_Name) then
         return;
      end if;

      Ada.Text_IO.Open (File, Ada.Text_IO.In_File, State_File_Name);
      while not End_Of_File (File) loop
         Get_Line (File, Line, Len);
         if Len > 2 then
            if Line (1 .. 2) = "S " then
               Show_Done := Line (3 .. Len) = "on";
            elsif Line (1 .. 2) = "U " or else Line (1 .. 2) = "D " then
               declare
                  Added : constant Boolean := Add (Line (3 .. Len));
               begin
                  if Added then
                     Done (Last) := Line (1) = 'D';
                  end if;
               end;
            end if;
         end if;
      end loop;
      Ada.Text_IO.Close (File);
   exception
      when Ada.Text_IO.Name_Error | Ada.Text_IO.Use_Error =>
         --  no readable state file: a fresh app
         if Ada.Text_IO.Is_Open (File) then
            Ada.Text_IO.Close (File);
         end if;
   end Load_Todos;

   --  Page rendering ----------------------------------------------------------

   procedure Put_Row
     (Buf : in out SU.Unbounded_String; Index : Positive);

   procedure Put_Row
     (Buf : in out SU.Unbounded_String; Index : Positive)
   is
      Title : constant String := Escaped (Title_Of (Index));
   begin
      --  The row is the semantic list item: named with the todo title,
      --  and the activation target (selecting the todo).
      SU.Append
        (Buf, "<li id=" & Q & "row-" & Img (Index) & Q
              & " aria-label=" & Q & Title & Q & " "
              & On_Click (Call ("select", Img (Index))) & ">");
      if Editing = Index then
         --  The edition replaces the item rendering by the edit input,
         --  holding the current title: it only exists while the edition
         --  is open. Both the validation and the blur commit it, with
         --  the text the user typed.
         SU.Append
           (Buf,
            "<input type=" & Q & "text" & Q & " id=" & Q & "editor" & Q
            & " size=" & Q & "40" & Q
            & " value=" & Q & Title & Q
            & " aria-label=" & Q & "Edit todo" & Q & " "
            & "onkeydown=" & Q
            & "if(event.key==='Enter'||event.keyCode===13){"
            & "event.preventDefault();"
            & Call ("commit", "encodeURIComponent(this.value)")
            & "}" & Q & " "
            & "onblur=" & Q
            & Call ("commit", "encodeURIComponent(this.value)")
            & Q & ">");
      else
         SU.Append
           (Buf, "<span class=" & Q & "title"
                 & (if Done (Index) then " done" else "")
                 & (if Selected = Index then " selected" else "") & Q & ">"
                 & Title & "</span>");
      end if;
      SU.Append (Buf, "</li>");
   end Put_Row;

   function Page_Html return String is
      Buf : SU.Unbounded_String := SU.Null_Unbounded_String;

      Has_Selection : constant Boolean := Selected in 1 .. Last;

      procedure Put (Text : String) is
      begin
         SU.Append (Buf, Text);
      end Put;

      function Disabled (Off : Boolean) return String is
        (if Off then "disabled " else "");
      --  The interface is stable: a control with no meaning in the
      --  current state stays in place and is disabled.
   begin
      Put ("<div id=" & Q & "page" & Q & " class=" & Q & "page" & Q & ">");

      --  Header: the creation line, then the Show Done List control
      Put ("<div id=" & Q & "header" & Q & " class=" & Q & "header" & Q
           & ">");
      Put ("<div id=" & Q & "creation" & Q & " class=" & Q & "creation" & Q
           & ">");
      Put ("<input type=" & Q & "text" & Q & " id=" & Q & "new-todo" & Q
           & " size=" & Q & "40" & Q & " value=" & Q & Q
           & " placeholder=" & Q & "What needs to be done?" & Q
           & " aria-label=" & Q & "New task" & Q & " "
           & "onkeydown=" & Q
           & "if(event.key==='Enter'||event.keyCode===13){"
           & "event.preventDefault();"
           & Call ("create",
                   "encodeURIComponent(document.getElementById"
                   & "('new-todo').value)")
           & "}" & Q & ">");
      Put ("<button type=" & Q & "button" & Q & " id=" & Q & "create" & Q
           & " "
           & On_Click
               (Call ("create",
                      "encodeURIComponent(document.getElementById"
                      & "('new-todo').value)"))
           & ">Create</button>");
      Put ("</div>");

      --  The Done zone display: a two-state control. Its role, its name
      --  and its state are on the box itself, so that the accessible
      --  tree holds exactly what the scenarios target (G015, G045).
      Put ("<div id=" & Q & "show-done" & Q & " class=" & Q & "show-done"
           & Q & " role=" & Q & "checkbox" & Q
           & " aria-label=" & Q & "Show Done List" & Q
           & " aria-checked=" & Q
           & (if Show_Done then "true" else "false") & Q
           & " tabindex=" & Q & "0" & Q & " "
           & On_Click (Call ("show")) & ">"
           & "<span class=" & Q & "mark" & Q & "></span>"
           & "<span class=" & Q & "name" & Q & ">Show Done List</span>"
           & "</div>");
      Put ("</div>");

      --  The body: the two zones side by side
      Put ("<div id=" & Q & "zones" & Q & " class=" & Q & "zones" & Q
           & ">");

      Put ("<div id=" & Q & "todo-zone" & Q & " class=" & Q & "zone" & Q
           & ">");
      Put ("<span id=" & Q & "todo-zone-name" & Q & " class=" & Q
           & "zone-name" & Q & ">To do</span>");
      Put ("<ul id=" & Q & "todo-list" & Q & " class=" & Q & "list" & Q
           & " aria-label=" & Q & "To do" & Q & ">");
      for I in 1 .. Last loop
         if not Done (I) then
            Put_Row (Buf, I);
         end if;
      end loop;
      Put ("</ul>");
      --  The controls under the list apply to its todos
      Put ("<div id=" & Q & "todo-actions" & Q & " class=" & Q & "actions"
           & Q & ">");
      Put ("<button type=" & Q & "button" & Q & " id=" & Q & "complete" & Q
           & " " & Disabled (not Has_Selection)
           & On_Click (Call ("complete")) & ">Complete</button>");
      Put ("<button type=" & Q & "button" & Q & " id=" & Q & "edit" & Q
           & " " & Disabled (not Has_Selection)
           & On_Click (Call ("edit")) & ">Edit</button>");
      Put ("<button type=" & Q & "button" & Q & " id=" & Q & "delete" & Q
           & " " & Disabled (not Has_Selection)
           & On_Click (Call ("delete")) & ">Delete</button>");
      Put ("</div>");
      Put ("</div>");

      --  The Done zone: it goes away as a whole — title, list, frame and
      --  the Forget control — when the Show control is unchecked; the
      --  To do zone then takes the whole width.
      Put ("<div id=" & Q & "done-zone" & Q & " class=" & Q & "zone" & Q
           & " " & (if Show_Done then "" else "hidden ") & ">");
      Put ("<span id=" & Q & "done-zone-name" & Q & " class=" & Q
           & "zone-name" & Q & ">Done</span>");
      Put ("<ul id=" & Q & "done-list" & Q & " class=" & Q & "list" & Q
           & " aria-label=" & Q & "Done" & Q & ">");
      for I in 1 .. Last loop
         if Done (I) then
            Put_Row (Buf, I);
         end if;
      end loop;
      Put ("</ul>");
      Put ("<div id=" & Q & "done-actions" & Q & " class=" & Q & "actions"
           & Q & ">");
      --  Nothing to forget with no completed todo: the control stays in
      --  place, insensitive (the interface does not move)
      Put ("<button type=" & Q & "button" & Q & " id=" & Q & "forget" & Q
           & " " & Disabled (not Any_Done)
           & On_Click (Call ("forget")) & ">Forget</button>");
      Put ("</div>");
      Put ("</div>");

      Put ("</div>");

      --  The status bar: the last row of the page, spanning its width,
      --  the counter's home.
      Put ("<div id=" & Q & "status" & Q & " class=" & Q & "status" & Q
           & "><span id=" & Q & "counter" & Q & " class=" & Q & "counter"
           & Q & ">" & Escaped (Counter_Text) & "</span></div>");

      Put ("</div>");
      return SU.To_String (Buf);
   end Page_Html;

   procedure Render (D : View_Data_Access) is
   begin
      --  One command: the page is either the previous rendering or the
      --  new one, never a half-built page a step could observe.
      D.Root.Inner_HTML (UTF (Page_Html));
      if Editing /= 0 then
         --  The edit input holds the keyboard while the edition is
         --  open: leaving it (the blur) is what commits the edition.
         D.Root.Execute ("querySelector('#editor')?.focus()");
      end if;
   end Render;

   procedure Refresh_All is
   begin
      for I in Views'Range loop
         if Views (I) /= null and then Views (I).Live then
            begin
               Render (Views (I));
            exception
               when others =>
                  --  A page that went away between the check and the
                  --  render: drop its view, the others go on.
                  Views (I).Live := False;
            end;
         end if;
      end loop;
   end Refresh_All;

   procedure Write_Page is
      --  The page a browser loads next: the same markup the live pages
      --  show, as a script the boot page runs while it parses.
      File : Ada.Text_IO.File_Type;
   begin
      Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Page_File_Name);
      Ada.Text_IO.Put
        (File, "document.getElementById('app').innerHTML='"
         & Js_Escaped (Page_Html) & "';");
      Ada.Text_IO.New_Line (File);
      Ada.Text_IO.Close (File);
   exception
      when Ada.Text_IO.Use_Error | Ada.Text_IO.Name_Error =>
         if Ada.Text_IO.Is_Open (File) then
            Ada.Text_IO.Close (File);
         end if;
   end Write_Page;

   procedure Changed is
   begin
      Save_Todos;
      Write_Page;
      Refresh_All;
   end Changed;

   --  Commands ---------------------------------------------------------------
   --  One per control, applied on the model, then rendered.

   procedure Commit_Edition (Text : String) is
      Idx     : constant Natural := Editing;
      Refused : Boolean := False;
      pragma Unreferenced (Refused);
   begin
      if Idx = 0 then
         return;
      end if;
      Editing := 0;
      if Idx in 1 .. Last and then Trimmed (Text) /= Title_Of (Idx) then
         --  An empty text destroys the todo, another todo's title is
         --  refused and the previous one stays
         Refused := not Rename (Idx, Text);
      end if;
      --  The selection may now point outside the model, or at a todo
      --  the Done zone does not show
      if Selected > Last or else Is_Done (Selected) then
         Selected := 0;
      end if;
      Changed;
   end Commit_Edition;

   procedure Commit_Open_Edition (D : View_Data_Access) is
   begin
      if Editing /= 0 then
         --  The page holds the text being edited: it is the one a blur
         --  commits, not the title the model still carries.
         declare
            Text : constant String :=
              Trimmed
                (Raw (D.Root.Execute ("querySelector('#editor')?.value ?? ''")));
         begin
            Commit_Edition (Text);
         end;
      end if;
   end Commit_Open_Edition;

   procedure Create_From (Text : String) is
      Refused : constant Boolean := not Add (Text);
      pragma Unreferenced (Refused);
   begin
      --  Empty text and a duplicate are refused alike: nothing is
      --  appended, and the field keeps what the user typed.
      Changed;
   end Create_From;

   procedure Select_Todo (D : View_Data_Access; Index : Natural) is
   begin
      if Index not in 1 .. Last or else Index = Selected then
         return;
      end if;
      --  Selecting another todo leaves the field: the edition commits
      --  first, like the blur of a real user.
      Commit_Open_Edition (D);
      if Index in 1 .. Last then
         Selected := Index;
         Changed;
      end if;
   end Select_Todo;

   procedure Press_Complete (D : View_Data_Access) is
   begin
      if Selected not in 1 .. Last then
         return;
      end if;
      Commit_Open_Edition (D);
      if Selected in 1 .. Last then
         --  The completion toggle applies to the selected todo, done or
         --  not: pressing it again uncompletes it.
         Toggle (Selected);
         --  A todo that moves into a collapsed Done zone leaves the
         --  eye, and with it the controls that apply to it
         if not Show_Done and then Done (Selected) then
            Selected := 0;
         end if;
         Changed;
      end if;
   end Press_Complete;

   procedure Press_Edit is
   begin
      if Editing /= 0 then
         --  Pressing Edit again cancels the edition, the title untouched
         Editing := 0;
      elsif Selected in 1 .. Last then
         Editing := Selected;
      else
         return;
      end if;
      Changed;
   end Press_Edit;

   procedure Press_Delete (D : View_Data_Access) is
   begin
      if Selected not in 1 .. Last then
         return;
      end if;
      Commit_Open_Edition (D);
      if Selected in 1 .. Last then
         --  No confirmation: the selection moves to the next todo of
         --  the same list, or clears when that list is now empty.
         Selected := Delete_And_Succeed (Selected);
         Changed;
      end if;
   end Press_Delete;

   procedure Press_Forget (D : View_Data_Access) is
   begin
      Commit_Open_Edition (D);
      Clear_Completed;
      if Selected > Last or else Is_Done (Selected) then
         Selected := 0;
      end if;
      --  The purge is persisted like any other change: a forgotten todo
      --  never comes back (cf. the storage rewrite in Save_Todos).
      Changed;
   end Press_Forget;

   procedure Press_Show (D : View_Data_Access) is
      Shown : constant Boolean := not Show_Done;
   begin
      Commit_Open_Edition (D);
      --  Unchecking clears a selection held by the Done zone before
      --  collapsing it: the controls never apply to an invisible todo
      if not Shown and then Is_Done (Selected) then
         Selected := 0;
      end if;
      Show_Done := Shown;
      Changed;
   end Press_Show;

   --  Page messages -----------------------------------------------------------

   function View_Of
     (Object : Base.Base_Type'Class)
      return View_Data_Access;

   function View_Of
     (Object : Base.Base_Type'Class)
      return View_Data_Access
   is
      Id : constant Gnoga.Types.Connection_ID :=
             Base.Connection_ID (Base.Base_Type (Object));
   begin
      for I in Views'Range loop
         if Views (I) /= null and then Views (I).Conn = Id then
            return Views (I);
         end if;
      end loop;
      return null;
   end View_Of;

   procedure On_View_Message
     (Object   : in out Base.Base_Type'Class;
      Event    : in     UX.UXString;
      Message  : in     UX.UXString;
      Continue :    out Boolean)
   is
      D   : constant View_Data_Access := View_Of (Object);
      Act : constant String := Raw (Event);
      Arg : constant String := Raw (Message);
   begin
      --  The page's own protocol: the markup carries, on each control,
      --  the message that control sends — nothing else reaches here.
      Continue := False;
      if D = null or else not D.Live then
         return;
      end if;
      Lock.Seize;
      begin
         if Act = "create" then
            Create_From (Unescaped (Arg));
         elsif Act = "commit" then
            Commit_Edition (Unescaped (Arg));
         elsif Act = "select" then
            Select_Todo
              (D,
               (if Arg'Length > 0 and then Arg (Arg'First) in '0' .. '9'
                then Natural'Value (Arg) else 0));
         elsif Act = "complete" then
            Press_Complete (D);
         elsif Act = "edit" then
            Press_Edit;
         elsif Act = "delete" then
            Press_Delete (D);
         elsif Act = "forget" then
            Press_Forget (D);
         elsif Act = "show" then
            Press_Show (D);
         end if;
      exception
         when others =>
            --  A message the page could not complete: keep serving, a
            --  failed step is more useful than a dead server.
            null;
      end;
      Lock.Release;
   end On_View_Message;

   --  Connection ---------------------------------------------------------------

   procedure On_Connect
     (Main_Window : in out Gnoga.Gui.Window.Window_Type'Class;
      Connection  :        access Gnoga.Application.Multi_Connect.Connection_Holder_Type)
   is
      D : constant View_Data_Access := new View_Data_Type;
   begin
      D.Conn := Base.Connection_ID (Base.Base_Type (Main_Window));
      Main_Window.Connection_Data (D, Dynamic => True);
      --  The window owns the view data: it is freed with the page.

      for I in Views'Range loop
         if Views (I) = null then
            Views (I) := D;
            exit;
         end if;
      end loop;
      --  Registered before rendering: the messages the page sends
      --  resolve their view by connection. A page beyond Max_Views is
      --  not registered, and its controls would stay inert: say so
      --  instead of failing silently.
      if View_Of (Main_Window) = null then
         Ada.Text_IO.Put_Line
           (Ada.Text_IO.Standard_Error,
            "todomvc (web): too many open pages, this one is not tracked");
      end if;

      --  The page is already in the browser (cf. html/boot.html and
      --  Page_File_Name): this view attaches to it, instead of building
      --  a second one beside it.
      D.Root.Attach (D.Conn, "app");
      D.Uid := SU.To_Unbounded_String (Img (Natural (D.Root.Unique_ID)));
      --  The message header of this page's controls: gnoga's own
      --  "<unique id>", so that a message finds this root.
      D.Root.On_Message_Handler (On_View_Message'Unrestricted_Access);

      Lock.Seize;
      begin
         --  The page was written before this connection existed: it
         --  learns its own message header now.
         Gnoga.Server.Connection.Execute_Script
           (D.Conn, UTF ("CTL='" & SU.To_String (D.Uid) & "';"));
         Render (D);
         --  The creation line holds the keyboard on a fresh app (spec)
         D.Root.Execute ("querySelector('#new-todo')?.focus()");
      exception
         when others =>
            null;
      end;
      Lock.Release;

      Connection.Hold;
      --  The page is gone: stop rendering it, and let the next
      --  connection take its slot.
      D.Live := False;
      for I in Views'Range loop
         if Views (I) = D then
            Views (I) := null;
         end if;
      end loop;
   end On_Connect;

   --  Serving ------------------------------------------------------------------

   function Server_Port return String is
      --  gnoga reads the same switch (and the same default) itself:
      --  the banner below only reports what will be served.
      use Ada.Command_Line;
      Prefix : constant String := "--gnoga-port=";
   begin
      for I in 1 .. Argument_Count loop
         declare
            Arg : constant String := Argument (I);
         begin
            if Arg'Length > Prefix'Length
              and then Arg
                (Arg'First .. Arg'First + Prefix'Length - 1) = Prefix
            then
               return Ada.Strings.Fixed.Trim
                 (Arg (Arg'First + Prefix'Length .. Arg'Last),
                  Ada.Strings.Both);
            end if;
         end;
      end loop;
      return "8080";
   end Server_Port;

begin
   Load_Todos;
   --  The page the first browser will load, from the state just read:
   --  written before serving, so that it is complete when it arrives.
   Write_Page;

   Gnoga.Application.Title ("ToDoMVC");
   --  The page title: the spec's window name (G005 maps the window to
   --  the page and its document for the Web backend).

   Ada.Text_IO.Put_Line
     (Ada.Text_IO.Standard_Error,
      "todomvc (web): serving on http://127.0.0.1:" & Server_Port);
   --  On the error output: the serving url is a status line, not a
   --  result — a scenario's captured standard output stays clean.

   Gnoga.Application.Multi_Connect.Initialize
     (Event   => On_Connect'Unrestricted_Access,
      Host    => "127.0.0.1",
      Port    => 8080,
      Verbose => False);
   Gnoga.Application.Multi_Connect.Message_Loop;

end TodoMvc;
