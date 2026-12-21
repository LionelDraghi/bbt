-----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026, Lionel Draghi
-----------------------------------------------------------------------------
--  Web implementation of the Editor witness app (cf. the behavior spec
--  in Apps/Editor/Editor.md), symmetric to the Mixer's (../../Mixer/web):
--  a gnoga server, the model in this process, one HTML rendering per
--  model change, driven by the webdriver GUI backend.
--
--  The Editor's subject matter is what the Mixer's was not: the focus.
--  The model therefore holds, on top of the document, the element that
--  owns the focus, and every rendering restores it (a re-rendering
--  rebuilds the elements, the browser's focus went with them). The
--  page reports its native focus changes back (onfocus on every
--  focusable element), so that the model and the page never disagree
--  about where the next key goes. Such a report updates the model and
--  renders nothing: no markup depends on the focus, and rebuilding
--  the page under the pointer would break the very click that moved
--  it.
--
--  The keys the application owns (the accelerators, the navigation
--  keys, Escape and Enter) are preventDefault'ed and reported by the
--  page's keydown listener (cf. html/boot.html), so the browser's own
--  reactions never race the model: no save dialog on Ctrl+S, no menu
--  bar on F10, no newline inserted behind the model's back. Plain
--  typing stays native and reaches the model through the input event.
--
--  Widget naming contract (cf. the spec's widget table): role and
--  accessible name are in the markup:
--
--    menubar        "Main menu"  the menu bar, holding the entries
--    menuitem       "File", "Navigate", "Help"
--                                the bar entries: the ARIA menu bar
--                                pattern's, always present, F10's
--                                destination (the focus lives on an
--                                entry, never on the bar itself)
--    menu           "File", "Navigate", "Help"
--                                the popups, one per entry and its
--                                child, in the DOM only while that
--                                menu is open
--    menuitem       "New", "Open...", "Save", "Quit", "Go to Line...",
--                   "About"      the items, in the DOM only while
--                                their menu is open, like the Mixer's
--                                dialog
--    textbox        "Text"       the document, multiline
--    status         "Status"     the buffer's file name, the caret
--                                position, "modified"
--    dialog         "Go to Line", "Open File", "About"
--
--  The role words are the contract's: the webdriver backend reads the
--  role attribute as it is written, so the markup carries exactly what
--  the scenarios target. "status" is the ARIA role the Mixer already
--  uses; there is no statusbar role in ARIA.
--
--  Model: the buffer (one string, LF-separated lines), the file it
--  saves to (no file on a fresh app: the next save writes
--  document.txt), the modified flag, the caret (line, column,
--  one-based), the open menu, the open dialog, and the focus. No
--  persistence beyond the files the application writes: the spec's
--  scenarios read the files, the application writes them.
--
--  Lifetime: the server serves pages until the runner ends the
--  process (G095 leaves windowless applications out of the close
--  step's scope, cf. the Mixer's README).
--
--  Port: 8080 by default, overridden by gnoga's own '--gnoga-port=<n>'
--  switch. The serving URL is printed on the error output before
--  serving, so that the backend can find it.
-----------------------------------------------------------------------------

with Ada.Characters.Latin_1;
with Ada.Command_Line;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with UXStrings;

with Gnoga.Application;
with Gnoga.Application.Multi_Connect;
with Gnoga.Gui.Base;
with Gnoga.Gui.View;
with Gnoga.Gui.Window;
with Gnoga.Server.Connection;
with Gnoga.Types;

procedure Editor is

   package SU    renames Ada.Strings.Unbounded;
   package UX    renames UXStrings;
   package Base  renames Gnoga.Gui.Base;
   package Latin renames Ada.Characters.Latin_1;

   --  Model ------------------------------------------------------------------

   Buffer      : SU.Unbounded_String := SU.Null_Unbounded_String;
   Buffer_File : SU.Unbounded_String := SU.Null_Unbounded_String;
   --  The file the buffer saves to; empty, the buffer is detached and
   --  the next save writes Default_File (the spec's The document)

   Default_File : constant String := "document.txt";

   Modified   : Boolean := False;
   Caret_Line : Positive := 1;
   Caret_Col  : Positive := 1;
   --  The caret position, one-based (the spec's The document)

   Menu_Open : SU.Unbounded_String := SU.Null_Unbounded_String;
   --  The open menu: "File", "Navigate" or "Help", empty when no menu
   --  is open. Its popup, and the popup's items, are in the DOM only
   --  while it is set.

   Focus_Id : SU.Unbounded_String := SU.To_Unbounded_String ("text");
   --  The id of the element that owns the focus: the model's answer to
   --  "where does the next key go" (the spec's The focus)

   GoTo_Open  : Boolean := False;
   GoTo_Text  : SU.Unbounded_String := SU.Null_Unbounded_String;
   Open_Open  : Boolean := False;
   Open_Text  : SU.Unbounded_String := SU.Null_Unbounded_String;
   About_Open : Boolean := False;
   Quit_Asked : Boolean := False;
   Focus_Before_Dialog : SU.Unbounded_String :=
                           SU.To_Unbounded_String ("text");
   --  The element that owned the focus when the open dialog was
   --  presented: a dialog returns the focus to it when it closes (the
   --  toolkit's native restore, the spec's Keyboard navigation)
   --  The dialogs, and the one state a closed page needs

   type Menu_Kind is (File_Menu, Navigate_Menu, Help_Menu);

   function Menu_Name (M : Menu_Kind) return String is
     (case M is
         when File_Menu     => "File",
         when Navigate_Menu => "Navigate",
         when Help_Menu     => "Help");

   type Item_Data is record
      Menu  : Menu_Kind;
      Label : SU.Unbounded_String;
   end record;

   type Item_Array is array (Positive range <>) of Item_Data;

   Items : constant Item_Array :=
     [(File_Menu,     SU.To_Unbounded_String ("New")),
      (File_Menu,     SU.To_Unbounded_String ("Open...")),
      (File_Menu,     SU.To_Unbounded_String ("Save")),
      (File_Menu,     SU.To_Unbounded_String ("Quit")),
      (Navigate_Menu, SU.To_Unbounded_String ("Go to Line...")),
      (Help_Menu,     SU.To_Unbounded_String ("About"))];

   --  Buffer and caret ----------------------------------------------------------

   function Target_File return String is
     (if SU.Length (Buffer_File) = 0
      then Default_File
      else SU.To_String (Buffer_File));

   function Line_Count return Positive is
      Result : Positive := 1;
      Text   : constant String := SU.To_String (Buffer);
   begin
      for C of Text loop
         if C = Latin.LF then
            Result := Result + 1;
         end if;
      end loop;
      return Result;
   end Line_Count;

   procedure Set_Caret_At_End is
      Text : constant String := SU.To_String (Buffer);
      Line : Positive := 1;
      Col  : Positive := 1;
   begin
      for C of Text loop
         if C = Latin.LF then
            Line := Line + 1;
            Col  := 1;
         else
            Col := Col + 1;
         end if;
      end loop;
      Caret_Line := Line;
      Caret_Col  := Col;
   end Set_Caret_At_End;
   --  The caret of a freshly set buffer: its end, where the next
   --  keystroke would land

   function Offset_Of (Line : Positive; Col : Positive) return Positive is
      Text    : constant String := SU.To_String (Buffer);
      Offset  : Natural := 0;
      At_Line : Positive := 1;
   begin
      for I in Text'Range loop
         if At_Line = Line then
            Offset := I - Text'First + (Col - 1);
            return Positive'Max (Offset, 1);
         end if;
         if Text (I) = Latin.LF then
            At_Line := At_Line + 1;
         end if;
      end loop;
      --  The caret is at or past the end: one past the buffer's last
      return Text'Length + 1;
   end Offset_Of;
   --  The one-based index of (Line, Col) in the buffer string, where
   --  the caret's next keystroke lands

   procedure Insert_At_Caret (Text : String) is
      Buffer_Text : constant String := SU.To_String (Buffer);
      At_Index    : constant Positive := Offset_Of (Caret_Line, Caret_Col);
   begin
      Buffer :=
        SU.To_Unbounded_String
          (Buffer_Text (Buffer_Text'First .. At_Index - 1)
           & Text
           & Buffer_Text (At_Index .. Buffer_Text'Last));
   end Insert_At_Caret;
   --  At_Index spans 1 .. Length + 1: the slice before it and the
   --  slice from it cover the buffer, and one of them is null

   --  Views ----------------------------------------------------------------------
   --  One view per connection, the Mixer's architecture: the page's
   --  root, and the messages the page sends back.

   type View_Data_Type;
   type View_Data_Access is access all View_Data_Type;

   type View_Data_Type is new Gnoga.Types.Connection_Data_Type with record
      Conn : Gnoga.Types.Connection_ID := Gnoga.Types.No_Connection;
      Live : Boolean := True;

      Root : Gnoga.Gui.View.View_Type;
   end record;

   Max_Views : constant := 4;
   type Views_Array is array (1 .. Max_Views) of View_Data_Access;
   Views : Views_Array := [others => null];

   --  Serialization ---------------------------------------------------------------
   --  gnoga dispatches every page message in its own task: one message
   --  at a time, the model and the renderings must not interleave.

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

   --  Helpers -----------------------------------------------------------------------

   Q : constant String := """";  --  a double quote, the markup delimiter

   function Img (Index : Natural) return String is
      S : constant String := Natural'Image (Index);
   begin
      if S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Img;

   function Entry_Id (M : Menu_Kind) return String is
     ("entry-" & Menu_Name (M));
   --  The bar entry of a menu, the focusable menuitem that opens it

   function Popup_Id (M : Menu_Kind) return String is
     ("popup-" & Menu_Name (M));
   --  The popup of a menu: the menu role element, in the DOM only
   --  while that menu is open

   function Item_Id (M : Menu_Kind; Index : Positive) return String is
     ("mi-" & Menu_Name (M) & "-" & Img (Index));
   --  An item of a menu's popup, named after its position in Items

   function UTF (Text : String) return UX.UXString is (UX.From_UTF_8 (Text));
   function Raw (Text : UX.UXString) return String is (UX.To_UTF_8 (Text));
   --  The gnoga API speaks UXString, the model speaks plain String

   function Escaped (Text : String) return String is
      Result : SU.Unbounded_String := SU.Null_Unbounded_String;
   begin
      for C of Text loop
         case C is
            when '&'      => SU.Append (Result, "&amp;");
            when '<'      => SU.Append (Result, "&lt;");
            when '>'      => SU.Append (Result, "&gt;");
            when '"'      => SU.Append (Result, "&quot;");
            when Latin.LF => SU.Append (Result, "&#10;");
            when others   => SU.Append (Result, C);
         end case;
      end loop;
      return SU.To_String (Result);
   end Escaped;
   --  The markup metacharacters of a text, replaced by their entities;
   --  a newline survives as one (the textarea's content)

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
   --  The reverse, for the page's encoded arguments (cf. html/boot.html)

   function Call (Event : String) return String is
     ("editor_send('" & Event & "')");

   function Call (Event : String; Argument : String) return String is
     ("editor_send('" & Event & "|'+" & Argument & ")");

   function On (Event : String; Script : String) return String is
     (" " & Event & "=" & Q & Script & Q);
   --  The handler of a control lives in the markup, so that a control
   --  rebuilt by a rendering stays live without a binding

   function Field (Text : String; Position : Positive) return String is
      First : Natural := Text'First;
      Count : Positive := 1;
      Bar   : Natural;
   begin
      loop
         Bar := Ada.Strings.Fixed.Index (Text (First .. Text'Last), "|");
         if Count = Position then
            if Bar = 0 then
               return Unescaped (Text (First .. Text'Last));
            else
               return Unescaped (Text (First .. Bar - 1));
            end if;
         end if;
         exit when Bar = 0;
         First := Bar + 1;
         Count := Count + 1;
      end loop;
      return "";
   end Field;
   --  The Position-th '|'-separated field of a message argument, URL
   --  decoded (the page encodes each field, '|' included)

   --  Rendering ------------------------------------------------------------------------

   function Status_Text return String is
     (Target_File
      & " Ln " & Img (Caret_Line) & ", Col " & Img (Caret_Col)
      & (if Modified then " modified" else ""));
   --  The spec's The document: the buffer's file name, the caret
   --  position, and "modified" from the first unsaved change

   function Page_Html return String is
      Buf : SU.Unbounded_String := SU.Null_Unbounded_String;

      procedure Put (Text : String) is
      begin
         SU.Append (Buf, Text);
      end Put;

   begin
      if Quit_Asked then
         --  Quit closed the application: the page goes away with it
         --  (the spec's The menus; no scenario asserts the closing,
         --  the webapp backend leaves windowless applications out of
         --  the close step's scope)
         return "";
      end if;

      Put ("<div id=""page"" class=""page"">");

      --  The menu bar: a composite of three entries, F10's destination
      --  (the spec's The menus). Each entry is a menuitem carrying the
      --  name of the menu it opens, and the popup — of role menu, the
      --  same name — is its child, in the DOM only while that menu is
      --  open, like the Mixer's dialog: what a scenario reads is what
      --  the page shows.
      Put ("<div id=""menubar"" class=""menubar"" role=""menubar"""
           & " aria-label=""Main menu"">");
      for M in Menu_Kind loop
         declare
            Name    : constant String := Menu_Name (M);
            Is_Open : constant Boolean := SU.To_String (Menu_Open) = Name;
         begin
            Put ("<div id=""" & Entry_Id (M) & """ class=""entry"""
                 & " role=""menuitem"" tabindex=""-1"""
                 & " aria-label=""" & Name & """"
                 & " aria-haspopup=""true"" aria-expanded="""
                 & (if Is_Open then "true" else "false") & """"
                 & On ("onfocus", Call ("focus|" & Entry_Id (M)))
                 & On ("onclick",
                       Call ("entry", "encodeURIComponent('" & Name & "')"))
                 & ">");
            Put ("<span class=""entry-title"">" & Name & "</span>");
            if Is_Open then
               Put ("<div id=""" & Popup_Id (M) & """ class=""popup"""
                    & " role=""menu"" aria-label=""" & Name & """"
                    & On ("onclick", "event.stopPropagation()") & ">");
               for I in Items'Range loop
                  if Items (I).Menu = M then
                     declare
                        Label : constant String :=
                                  SU.To_String (Items (I).Label);
                     begin
                        Put ("<div id=""" & Item_Id (M, I)
                             & """ class=""menuitem"" role=""menuitem"""
                             & " tabindex=""-1"" aria-label="""
                             & Escaped (Label) & """"
                             & On ("onfocus",
                                   Call ("focus|" & Item_Id (M, I)))
                             & On ("onclick",
                                   Call ("item",
                                         "encodeURIComponent('" & Name & "')"
                                         & "+'|'+encodeURIComponent('"
                                         & Label & "')")
                                   & "; event.stopPropagation()")
                             & ">" & Escaped (Label) & "</div>");
                     end;
                  end if;
               end loop;
               Put ("</div>");
            end if;
            Put ("</div>");
         end;
      end loop;
      Put ("</div>");

      --  The document: the spec's Text field, multiline. Its content
      --  reaches the model through the page's document-level input
      --  listener (cf. html/boot.html): no handler of its own, every
      --  field reports itself the same way. Its focus is reported like
      --  any other focusable element's, so that a click in the field
      --  after leaving the menu bar returns the model's focus to it.
      Put ("<textarea id=""text"" class=""text"" role=""textbox"""
           & " aria-label=""Text"" aria-multiline=""true"""
           & " spellcheck=""false"""
           & On ("onfocus", Call ("focus|text"))
           & ">" & Escaped (SU.To_String (Buffer)) & "</textarea>");

      --  The status bar: the last row of the window, the spec's Status
      Put ("<div id=""status"" class=""status"" role=""status"""
           & " aria-label=""Status"" aria-live=""polite"">"
           & Escaped (Status_Text) & "</div>");

      --  The Go to Line dialog: not part of the window, it opens above
      --  it, holding its field and its Go and Cancel buttons
      if GoTo_Open then
         Put ("<div class=""dialog"" role=""dialog"""
              & " aria-label=""Go to Line"">");
         Put ("<div class=""dialog-box"">");
         Put ("<span class=""dialog-text"">Go to line</span>");
         Put ("<input type=""text"" id=""goto-value"" class=""dialog-field"""
              & " role=""textbox"" aria-label=""Line number"""
              & " value=""" & Escaped (SU.To_String (GoTo_Text)) & """>");
         Put ("<div class=""dialog-actions"">");
         Put ("<button type=""button"" id=""goto-ok"""
              & On ("onclick", Call ("goto-go")) & ">Go</button>");
         Put ("<button type=""button"" id=""goto-cancel"""
              & On ("onclick", Call ("goto-cancel")) & ">Cancel</button>");
         Put ("</div></div></div>");
      end if;

      --  The Open File dialog: the buffer's new content and file
      if Open_Open then
         Put ("<div class=""dialog"" role=""dialog"""
              & " aria-label=""Open File"">");
         Put ("<div class=""dialog-box"">");
         Put ("<span class=""dialog-text"">Open file</span>");
         Put ("<input type=""text"" id=""open-name"" class=""dialog-field"""
              & " role=""textbox"" aria-label=""File name"""
              & " value=""" & Escaped (SU.To_String (Open_Text)) & """>");
         Put ("<div class=""dialog-actions"">");
         Put ("<button type=""button"" id=""open-ok"""
              & On ("onclick", Call ("open-go")) & ">Open</button>");
         Put ("<button type=""button"" id=""open-cancel"""
              & On ("onclick", Call ("open-cancel")) & ">Cancel</button>");
         Put ("</div></div></div>");
      end if;

      --  The About dialog: the application name, and its dismissal
      if About_Open then
         Put ("<div class=""dialog"" role=""dialog"" aria-label=""About"">");
         Put ("<div class=""dialog-box"">");
         Put ("<span class=""dialog-text"">Editor</span>");
         Put ("<div class=""dialog-actions"">");
         Put ("<button type=""button"" id=""about-close"""
              & On ("onclick", Call ("about-close")) & ">Close</button>");
         Put ("</div></div></div>");
      end if;

      Put ("</div>");
      return SU.To_String (Buf);
   end Page_Html;

   procedure Render (D : View_Data_Access) is
   begin
      --  One command: the page is either the previous rendering or the
      --  new one, never a half-built page a step could observe.
      D.Root.Inner_HTML (UTF (Page_Html));

      --  A rendering rebuilt the elements: the focus the model holds
      --  goes back where it belongs, with the caret inside the text
      --  field. The restore fires the element's onfocus, which reports
      --  the focus the model already holds, and changes nothing.
      Gnoga.Server.Connection.Execute_Script
        (D.Conn,
         UTF ("var e=document.getElementById('" & SU.To_String (Focus_Id)
              & "');"
              & "if(e){e.focus();"
              & "if(e.id=='text'){"
              & "var o=" & Img (Offset_Of (Caret_Line, Caret_Col) - 1) & ";"
              & "if(e.setSelectionRange){e.setSelectionRange(o,o);}"
              & "}}"));
   end Render;
   --  The caret offset is one-based in the model, zero-based in the
   --  browser's selection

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

   procedure Changed is
   begin
      Refresh_All;
   end Changed;

   --  Commands --------------------------------------------------------------------------
   --  One per menu item and accelerator, applied on the model, then
   --  rendered. The dialogs' validations and dismissals are the same
   --  kind of command.

   procedure Close_Dialogs is
   begin
      GoTo_Open  := False;
      Open_Open  := False;
      About_Open := False;
   end Close_Dialogs;

   procedure Cmd_New is
   begin
      Buffer      := SU.Null_Unbounded_String;
      Buffer_File := SU.Null_Unbounded_String;
      Modified    := False;
      Caret_Line  := 1;
      Caret_Col   := 1;
      Menu_Open   := SU.Null_Unbounded_String;
      Close_Dialogs;
      Changed;
   end Cmd_New;

   procedure Cmd_Save is
      use Ada.Text_IO;
      File : File_Type;
   begin
      begin
         Create (File, Out_File, Target_File);
         Put (File, SU.To_String (Buffer));
         Close (File);
         Modified := False;
      exception
         when others =>
            if Is_Open (File) then
               Close (File);
            end if;
            --  The save failed: the buffer stays modified, and the
            --  status bar keeps saying so
            null;
      end;
      Changed;
   end Cmd_Save;

   procedure Cmd_Open_Dialog is
   begin
      Close_Dialogs;
      Open_Open := True;
      Open_Text := SU.Null_Unbounded_String;
      Menu_Open := SU.Null_Unbounded_String;
      Focus_Before_Dialog := Focus_Id;
      Focus_Id  := SU.To_Unbounded_String ("open-name");
      Changed;
   end Cmd_Open_Dialog;

   procedure Cmd_Goto_Dialog is
   begin
      Close_Dialogs;
      GoTo_Open := True;
      GoTo_Text := SU.Null_Unbounded_String;
      Menu_Open := SU.Null_Unbounded_String;
      Focus_Before_Dialog := Focus_Id;
      Focus_Id  := SU.To_Unbounded_String ("goto-value");
      Changed;
   end Cmd_Goto_Dialog;

   procedure Cmd_About is
   begin
      Close_Dialogs;
      About_Open := True;
      Menu_Open  := SU.Null_Unbounded_String;
      Focus_Before_Dialog := Focus_Id;
      Focus_Id   := SU.To_Unbounded_String ("about-close");
      Changed;
   end Cmd_About;

   procedure Cmd_Quit is
   begin
      Quit_Asked := True;
      Changed;
   end Cmd_Quit;

   procedure Validate_Goto is
      Text : constant String := SU.To_String (GoTo_Text);
   begin
      --  A number greater than the line count goes to the last line
      --  (the spec's Go to Line); anything that is not a number keeps
      --  the dialog open and the model untouched
      declare
         Line : Positive;
      begin
         Line := Positive'Value (Text);
         if Line > Line_Count then
            Line := Line_Count;
         end if;
         Caret_Line := Line;
         Caret_Col  := 1;
         GoTo_Open  := False;
         Focus_Id   := Focus_Before_Dialog;
         Changed;
      exception
         when Constraint_Error =>
            null;
      end;
   end Validate_Goto;

   procedure Validate_Open is
      use Ada.Text_IO;
      Name : constant String := SU.To_String (Open_Text);
      File : File_Type;
   begin
      if not Ada.Directories.Exists (Name) then
         --  A file that is not there opens nothing: the dialog stays
         --  open, the model untouched
         return;
      end if;

      Open (File, In_File, Name);
      Buffer := SU.Null_Unbounded_String;
      while not End_Of_File (File) loop
         declare
            Line : String (1 .. 4096);
            Len  : Natural;
         begin
            Get_Line (File, Line, Len);
            SU.Append (Buffer, Line (Line'First .. Len));
            if not End_Of_File (File) then
               SU.Append (Buffer, String'(1 => Latin.LF));
            end if;
         exception
            when others =>
               null;
         end;
      end loop;
      Close (File);

      Buffer_File := SU.To_Unbounded_String (Name);
      Modified    := False;
      Caret_Line  := 1;
      Caret_Col   := 1;
      Open_Open   := False;
      Focus_Id    := Focus_Before_Dialog;
      Changed;
   exception
      when others =>
         if Ada.Text_IO.Is_Open (File) then
            Close (File);
         end if;
         --  A file that cannot be read opens nothing: the dialog
         --  stays open, the model untouched
         null;
   end Validate_Open;

   --  Keys and the focus -------------------------------------------------------------------
   --  The page reports the keys the application owns (cf.
   --  html/boot.html) and its native focus changes; the model decides
   --  what a key does from the context it holds: the open dialog, the
   --  open menu, the focused element.

   procedure Focus_Is (Id : String) is
      function Is_Item_Id return Boolean is
        (Id'Length > 3 and then Id (Id'First .. Id'First + 2) = "mi-");
   begin
      --  A stale report: the page names an element it no longer
      --  renders — a closed menu's item, or any element behind an
      --  open dialog, which holds the focus (cf. the spec's
      --  Accelerators). The focus the model holds stands.
      if Is_Item_Id and then SU.Length (Menu_Open) = 0 then
         return;
      end if;
      if GoTo_Open or else Open_Open or else About_Open then
         return;
      end if;
      --  A focus the model already holds changes nothing: this is
      --  what keeps the restore-then-report cycle from looping
      if SU.To_String (Focus_Id) /= Id then
         --  No rendering: the focus is the only thing that moved, and
         --  no markup depends on it. Rendering here would rebuild the
         --  page under the pointer, in the middle of the click that
         --  moved the focus.
         Focus_Id := SU.To_Unbounded_String (Id);
      end if;
   end Focus_Is;

   function Entry_Index (Id : String) return Natural is
      --  The position in the menu bar of an entry id: 1 .. 3 for the
      --  File, Navigate and Help menuitems, 0 for any other id (the
      --  text field, a menu's item)
   begin
      for M in Menu_Kind loop
         if Id = Entry_Id (M) then
            return Menu_Kind'Pos (M) + 1;
         end if;
      end loop;
      return 0;
   end Entry_Index;

   Menu_Count : constant Positive := Menu_Kind'Pos (Menu_Kind'Last) + 1;

   function Menu_Position (Name : String) return Natural is
      --  The position of a menu in the bar, 0 when no menu is named
   begin
      for M in Menu_Kind loop
         if Name = Menu_Name (M) then
            return Menu_Kind'Pos (M) + 1;
         end if;
      end loop;
      return 0;
   end Menu_Position;

   procedure Open_Menu (M : Menu_Kind; Focus_First_Item : Boolean) is
      --  Opens a menu; when Focus_First_Item, the focus moves into it,
      --  on its first item (the spec's Keyboard navigation, Down on an
      --  entry). A press on the entry opens the menu but leaves the
      --  focus on that entry, as the click left it: moving the focus
      --  twice for one press would have two renderings race for it.
   begin
      Menu_Open := SU.To_Unbounded_String (Menu_Name (M));
      if Focus_First_Item then
         for I in Items'Range loop
            if Items (I).Menu = M then
               Focus_Id := SU.To_Unbounded_String (Item_Id (M, I));
               exit;
            end if;
         end loop;
      else
         Focus_Id := SU.To_Unbounded_String (Entry_Id (M));
      end if;
      Changed;
   end Open_Menu;

   procedure Move_Menu (Right : Boolean) is
      --  Right and Left move between the bar entries, wrapping around
      --  from Help back to File and from File back to Help (the spec's
      --  Keyboard navigation). While a menu is open they switch menus
      --  instead: the new one opens and the focus moves into it, on
      --  its first item.
      Current : Natural := Entry_Index (SU.To_String (Focus_Id));
      Target  : Positive;
   begin
      if Current = 0 then
         --  The focus is in an open menu's popup: the entries are
         --  counted from the open menu, so that Right opens the next
         --  one and Left the previous one
         Current := Menu_Position (SU.To_String (Menu_Open));
      end if;
      if Current = 0 then
         --  The focus is outside the menu bar: the arrows are the text
         --  field's, and they move the caret there
         return;
      end if;
      if Right then
         Target := (Current mod Menu_Count) + 1;
      else
         Target := ((Current + Menu_Count - 2) mod Menu_Count) + 1;
      end if;
      declare
         M : constant Menu_Kind := Menu_Kind'Val (Target - 1);
      begin
         if SU.Length (Menu_Open) > 0 then
            Open_Menu (M, Focus_First_Item => True);
         else
            Focus_Id := SU.To_Unbounded_String (Entry_Id (M));
            Changed;
         end if;
      end;
   end Move_Menu;

   procedure Open_Focused_Menu is
      --  Down on an entry opens its menu and moves the focus to the
      --  menu's first item; from anywhere else, it does nothing
      Current : constant Natural := Entry_Index (SU.To_String (Focus_Id));
   begin
      if Current > 0 then
         Open_Menu (Menu_Kind'Val (Current - 1), Focus_First_Item => True);
      end if;
   end Open_Focused_Menu;

   type Item_Indexes is array (Positive range <>) of Positive;

   procedure Move_Item (Down : Boolean) is
      --  Up and Down move between the items of the open menu,
      --  wrapping around; with no menu open, Down opens the focused
      --  entry's menu and moves the focus to its first item
      Open_Name : constant String := SU.To_String (Menu_Open);
      Indices   : Item_Indexes (1 .. Items'Length);
      Count     : Natural := 0;
      Current   : Natural := 0;
   begin
      if Open_Name = "" then
         Open_Focused_Menu;
         return;
      end if;

      for M in Menu_Kind loop
         if Open_Name = Menu_Name (M) then
            for I in Items'Range loop
               if Items (I).Menu = M then
                  Count := Count + 1;
                  Indices (Count) := I;
                  if SU.To_String (Focus_Id) = Item_Id (M, I) then
                     Current := Count;
                  end if;
               end if;
            end loop;

            if Count > 0 then
               declare
                  Next : constant Positive :=
                           (if Current = 0
                            then 1
                            else (if Down
                                  then (Current mod Count) + 1
                                  else ((Current + Count - 2) mod Count) + 1));
               begin
                  Focus_Id := SU.To_Unbounded_String
                                (Item_Id (M, Indices (Next)));
                  Changed;
               end;
            end if;
            return;
         end if;
      end loop;
   end Move_Item;

   procedure On_Key (Key : String) is
   begin
      if GoTo_Open then
         if Key = "Escape" then
            GoTo_Open := False;
            Focus_Id  := Focus_Before_Dialog;
            Changed;
         elsif Key = "Enter" then
            Validate_Goto;
         end if;
         --  Every other key is dialog-scoped: a window accelerator
         --  never fires while a dialog has the focus (the spec's
         --  Accelerators, the witness's subject matter)
      elsif Open_Open then
         if Key = "Escape" then
            Open_Open := False;
            Focus_Id  := Focus_Before_Dialog;
            Changed;
         elsif Key = "Enter" then
            Validate_Open;
         end if;
      elsif About_Open then
         if Key = "Escape" then
            About_Open := False;
            Focus_Id   := Focus_Before_Dialog;
            Changed;
         end if;
      else
         --  The main window: the accelerators and the menu navigation
         if Key = "F10" then
            --  The focus moves to the menu bar, that is to its first
            --  entry: a composite whose focus never sits on the bar
            --  itself (the spec's Keyboard navigation)
            Menu_Open := SU.Null_Unbounded_String;
            Focus_Id  := SU.To_Unbounded_String (Entry_Id (File_Menu));
            Changed;
         elsif Key = "F1" then
            --  As if the Help entry had been pressed: the menu opens
            --  and the focus moves to its first item (the spec's
            --  Keyboard navigation)
            Open_Menu (Help_Menu, Focus_First_Item => True);
         elsif Key = "Escape" then
            --  Closes the open menu and returns the focus to the menu's
            --  entry in the bar (the toolkit's own convention, the
            --  spec's Keyboard navigation). With no menu open, Escape
            --  leaves the focus where it is.
            if SU.Length (Menu_Open) > 0 then
               declare
                  Closed : constant Menu_Kind := Menu_Kind'Val
                    (Menu_Position (SU.To_String (Menu_Open)) - 1);
               begin
                  Menu_Open := SU.Null_Unbounded_String;
                  Focus_Id  := SU.To_Unbounded_String (Entry_Id (Closed));
                  Changed;
               end;
            end if;
         elsif Key = "Enter" then
            if SU.To_String (Focus_Id) = "text" then
               --  The newline the page's keydown listener cancelled:
               --  the model inserts it (cf. html/boot.html), the caret
               --  goes to the start of the new line
               Insert_At_Caret (String'(1 => Latin.LF));
               Modified := True;
               Set_Caret_At_End;
               Changed;
            end if;
         elsif Key = "ArrowRight" then
            Move_Menu (Right => True);
         elsif Key = "ArrowLeft" then
            Move_Menu (Right => False);
         elsif Key = "ArrowDown" then
            Move_Item (Down => True);
         elsif Key = "ArrowUp" then
            Move_Item (Down => False);
         elsif Key = "Ctrl+n" then
            Cmd_New;
         elsif Key = "Ctrl+o" then
            Cmd_Open_Dialog;
         elsif Key = "Ctrl+s" then
            Cmd_Save;
         elsif Key = "Ctrl+g" then
            Cmd_Goto_Dialog;
         end if;
      end if;
   end On_Key;

   procedure Run_Item (Menu : String; Label : String) is
   begin
      --  Pressing an item triggers its action and closes the menu; the
      --  focus returns to the menu's entry in the bar, unless the
      --  action opens a dialog, which takes the focus (the spec's
      --  Keyboard navigation)
      Menu_Open := SU.Null_Unbounded_String;
      Focus_Id  := SU.To_Unbounded_String
        (Entry_Id (Menu_Kind'Val (Menu_Position (Menu) - 1)));
      if Menu = "File" then
         if Label = "New" then
            Cmd_New;
            return;
         elsif Label = "Open..." then
            Cmd_Open_Dialog;
            return;
         elsif Label = "Save" then
            Cmd_Save;
            return;
         elsif Label = "Quit" then
            Cmd_Quit;
            return;
         end if;
      elsif Menu = "Navigate" then
         if Label = "Go to Line..." then
            Cmd_Goto_Dialog;
            return;
         end if;
      elsif Menu = "Help" then
         if Label = "About" then
            Cmd_About;
            return;
         end if;
      end if;
      --  An item that reached no command: back to the bar entry
      Changed;
   end Run_Item;

   procedure On_Field (Id : String; Value : String) is
   begin
      if Id = "text" then
         if SU.To_String (Buffer) /= Value then
            Buffer   := SU.To_Unbounded_String (Value);
            Modified := True;
            Set_Caret_At_End;
            Changed;
         end if;
      elsif Id = "goto-value" then
         GoTo_Text := SU.To_Unbounded_String (Value);
      elsif Id = "open-name" then
         Open_Text := SU.To_Unbounded_String (Value);
      end if;
   end On_Field;

   --  Page messages ---------------------------------------------------------------------------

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

      --  debug trace

      use Ada.Text_IO;
      Log : File_Type;
   begin
      --  The page's own protocol: the markup carries, on each control,
      --  the message that control sends — nothing else reaches here.
      Continue := False;
      if D = null or else not D.Live then
         return;
      end if;
      Lock.Seize;
      begin
         if Act = "key" then
            On_Key (Unescaped (Arg));
         elsif Act = "focus" then
            Focus_Is (Arg);
         elsif Act = "field" then
            On_Field (Field (Arg, 1), Field (Arg, 2));
         elsif Act = "entry" then
            declare
               Name : constant String := Field (Arg, 1);
            begin
               for M in Menu_Kind loop
                  if Name = Menu_Name (M) then
                     if SU.To_String (Menu_Open) = Name then
                        --  Pressing the entry of the open menu closes it
                        --  and keeps the focus on the entry
                        Menu_Open := SU.Null_Unbounded_String;
                        Focus_Id  :=
                          SU.To_Unbounded_String (Entry_Id (M));
                        Changed;
                     else
                        --  Opening a menu moves the focus to its
                        --  first item, as a press on the entry does
                        Open_Menu (M, Focus_First_Item => True);
                     end if;
                  end if;
               end loop;
            end;
         elsif Act = "item" then
            Run_Item (Field (Arg, 1), Field (Arg, 2));
         elsif Act = "goto-go" then
            Validate_Goto;
         elsif Act = "goto-cancel" then
            GoTo_Open := False;
            Focus_Id  := Focus_Before_Dialog;
            Changed;
         elsif Act = "open-go" then
            Validate_Open;
         elsif Act = "open-cancel" then
            Open_Open := False;
            Focus_Id  := Focus_Before_Dialog;
            Changed;
         elsif Act = "about-close" then
            About_Open := False;
            Focus_Id   := Focus_Before_Dialog;
            Changed;
         end if;
      exception
         when others =>
            --  A message the page could not complete: keep serving, a
            --  failed step is more useful than a dead server.
            null;
      end;
      Lock.Release;
   end On_View_Message;

   --  Connection ---------------------------------------------------------------------------------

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
            "editor (web): too many open pages, this one is not tracked");
      end if;

      --  The page is already in the browser (cf. html/boot.html): its
      --  root is empty, and this view fills it — from here on, the
      --  controls exist and the messages they send can be delivered.
      D.Root.Attach (D.Conn, "app");

      D.Root.On_Message_Handler (On_View_Message'Unrestricted_Access);

      Lock.Seize;
      begin
         --  The page learns its own message header, gnoga's own
         --  "<unique id>", then receives the rendering: the controls
         --  are live from the very first one.
         Gnoga.Server.Connection.Execute_Script
           (D.Conn, UTF ("CTL='" & Img (Natural (D.Root.Unique_ID)) & "';"));
         Render (D);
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

   --  Serving --------------------------------------------------------------------------------------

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
   Gnoga.Application.Title ("Editor");
   --  The page title: the spec's window name (G005 maps the window to
   --  the page and its document for the Web backend).

   Ada.Text_IO.Put_Line
     (Ada.Text_IO.Standard_Error,
      "editor (web): serving on http://127.0.0.1:" & Server_Port);
   --  On the error output: the serving url is a status line, not a
   --  result — a scenario's captured standard output stays clean.

   Gnoga.Application.Multi_Connect.Initialize
     (Event   => On_Connect'Unrestricted_Access,
      Host    => "127.0.0.1",
      Port    => 8080,
      Verbose => False);
   Gnoga.Application.Multi_Connect.Message_Loop;

end Editor;
