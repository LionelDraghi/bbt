-----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-----------------------------------------------------------------------------
--  Web implementation of the Mixer witness app (cf. the behavior spec
--  in Apps/Mixer/Mixer.md), symmetric to the GTK 4 and Adi2 ones
--  (../gtk4/src/mixer.adb, ../adi2/src/mixer.adb): same model, same
--  widget naming contract, same storage format, driven by the
--  webdriver GUI backend instead of AT-SPI or Adi2's bridge.
--
--  The application is a gnoga server: the model lives in this process,
--  the browser page is the spec's "window" (G005: the page and its
--  document), and every connection owns one view of it.
--
--  A view is the page's markup, rendered here and installed in one
--  step: the content of the page root is one HTML string built from
--  the model, and every interaction arrives as one message from the
--  page, carrying its own argument (the channel name and the level a
--  value is set to, the pressed button). The page is then rendered
--  again, from the new model. Nothing is kept between the page and the
--  server but the model: the visible state, the accessible names and
--  the states the scenarios read (the two levels, the solo state, the
--  dialog being open) are always those of the last rendering, and a
--  step never observes a half-built page, since a rendering is one
--  command.
--
--  The page carries no control before the application is attached to
--  it: gnoga hands a connection over a moment after the document is
--  served, and a message sent before that moment has no route back to
--  the model — a control shown then would take the user's move and
--  apply it late, after the step that made it. The boot page is
--  therefore the empty root the view fills on connect (cf.
--  html/boot.html), and the scenarios find the controls from the first
--  rendering on.
--
--  Widget naming contract (cf. the spec's widget table): role and
--  accessible name are in the markup, so that scenarios resolve every
--  control by role + accessible name:
--
--    slider         "Volume"     the channel level, the pointer and
--                                arrow-key projection (G085)
--    spinbutton     "Level"      the same model value, the typed and
--                                stepped one (G090)
--    region         "Bass", "Treble"   the two channel groups
--    listbox        "Presets"    its options "Flat", "Vocal", "Loud"
--    radio          "Bass", "Treble", "None"   the solo exclusive group
--    button         "Apply"      the only way to reach the model
--    dialog         "Confirm"    opens above the window on Apply,
--                                holding its OK and Cancel buttons
--    status         the announced text: the confirmation's outcome
--
--  The valued widgets carry no text of their own: the slider is named
--  by the label that precedes it in tree order ("Volume"), the
--  spinbutton by the one that precedes it ("Level"); the current level
--  shows beside them, so the level needs no label of its own. A
--  browser exposes no label-to-control association to a client that is
--  not an assistive one, so the role and the name are written
--  explicitly, in ARIA: what the backend reads is what a reader gets.
--
--  Layout, as the spec draws it: one page of three horizontal bands —
--  the channel row on top (the two regions side by side, Bass on the
--  left, Treble on the right, each with its vertical Volume slider,
--  its Level spinbutton and the level shown beside them), the preset
--  list under it, then the solo group, the Apply control, and the
--  status line as the last row.
--
--  Model: the two levels, the solo option and the announced status.
--  The mute toggle is not there yet — it carries a state no step of
--  the spec's Features chapter reads, and waits for the widget-state
--  vocabulary (G045), as it does in the GTK 4 witness.
--
--  Persistence: 'mixer.state' in the current directory, with one
--  'C <channel> <level>' line per channel, plus a 'S <option>' line for
--  the solo state ('none' on a fresh app). It is written when the
--  confirmation is accepted, never on exit and never on an unconfirmed
--  change: an unconfirmed change is lost, and a restart shows the last
--  accepted model.
--
--  Lifetime: the server serves pages until the runner ends the process
--  — closing the page does not stop the application (the spec leaves
--  windowless applications out of the close step's scope, cf. G095).
--
--  Port: 8080 by default, overridden by gnoga's own '--gnoga-port=<n>'
--  switch. The serving URL is printed on the error output before
--  serving, so that the backend can find the port.
-----------------------------------------------------------------------------

with Ada.Characters.Latin_1;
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
with Gnoga.Server.Connection;
with Gnoga.Types;

procedure Mixer is

   package SU   renames Ada.Strings.Unbounded;
   package UX   renames UXStrings;
   package Base renames Gnoga.Gui.Base;

   --  Model ------------------------------------------------------------------

   type Channel_Kind is (Bass, Treble);
   type Level_Range  is range 0 .. 10;

   Default_Level : constant Level_Range := 5;
   --  The level of a fresh channel, on both channels: the spec's
   --  Functionality section

   type Levels_Array is array (Channel_Kind) of Level_Range;

   Levels      : Levels_Array := [others => Default_Level];
   Solo_Option : SU.Unbounded_String := SU.To_Unbounded_String ("none");
   --  The solo state the model persists: 'none' is the released state,
   --  and one exclusive option is active at a time (choosing Bass
   --  releases Treble and None)

   Confirm_Open : Boolean := False;
   --  Whether the dialog is up: the page renders it above the window,
   --  and nothing reaches the disk before the confirmation is accepted
   --  (cf. Persistence)

   Announced : SU.Unbounded_String := SU.Null_Unbounded_String;
   --  The status line: the last announced outcome, empty on a fresh app

   State_File_Name : constant String := "mixer.state";

   function Image (L : Level_Range) return String is
      S : constant String := Level_Range'Image (L);
   begin
      --  Ada 2022 spells a scalar image without a leading space, the
      --  older rule with one: the trimmed form is the page's and the
      --  file's format.
      if S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Image;

   function Channel_Name (C : Channel_Kind) return String is
     (case C is
         when Bass   => "Bass",
         when Treble => "Treble");

   function Solo_Name (Option : String) return String is
     (if Option = "None" then "none" else Option);
   --  An option's spelling in the state file: the released state is
   --  written 'none', the published option name in lowercase, while the
   --  page's option carries the name the spec gives it, 'None' (cf.
   --  Persistence)

   procedure Set_Level (C : Channel_Kind; Value : Level_Range) is
   begin
      Levels (C) := Value;
   end Set_Level;
   --  The model's own mutation: the caller's is the intent (G085,
   --  G090), the model's the value it holds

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
   --  gnoga dispatches every page message in its own task: two value
   --  sets (the slider and the spinbutton, the two projections of one
   --  model value) may then run at the same time, and the model and
   --  the renderings would interleave. One message at a time.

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
      while First <= Last
        and then Text (First) in ' ' | Ada.Characters.Latin_1.HT
      loop
         First := First + 1;
      end loop;
      while Last >= First
        and then Text (Last) in ' ' | Ada.Characters.Latin_1.HT
      loop
         Last := Last - 1;
      end loop;
      return Text (First .. Last);
   end Trimmed;

   function Img (Index : Natural) return String is
      S : constant String := Natural'Image (Index);
   begin
      if S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Img;
   --  The page's uid is gnoga's own unique id, a number written as a
   --  message header: no blank, no separator

   function UTF (Text : String) return UX.UXString is (UX.From_UTF_8 (Text));
   function Raw (Text : UX.UXString) return String is (UX.To_UTF_8 (Text));
   --  The gnoga API speaks UXString, the model speaks plain String.

   --  Markup and messages ------------------------------------------------------

   function Escaped (Text : String) return String;
   --  The markup metacharacters of a text, replaced by their entities:
   --  the status line's text goes into markup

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
     ("mix_send('" & Event & "|')");
   --  A control that carries no argument: the pressed button, whose
   --  name is the event itself

   function Call (Event : String; Argument : String) return String is
     ("mix_send('" & Event & "|'+" & Argument & ")");
   --  The JavaScript a control runs: the message a page sends back is
   --  "<uid>|<event>|<argument>", gnoga's own message format, where the
   --  uid is the page's own (cf. html/boot.html): mix_send adds it. The
   --  argument is a JavaScript expression the page encodes with
   --  encodeURIComponent, so that no separator, quote or space of a
   --  text ever reaches the protocol — a composite argument (a channel
   --  and its level) builds its own fields with the same separator, '|'.

   function On (Event : String; Script : String) return String is
     (" " & Event & "=" & Q & Script & Q);
   --  The handler of a control lives in the markup, so that a control
   --  rebuilt by a rendering stays live without a binding. The leading
   --  blank separates it from the attribute before it.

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
   --  decoded: "Bass|7" is the channel and the level a value set
   --  carries, the two facts a command needs.

   function Word (Text : String; Position : Positive) return String is
      First : Natural := Text'First;
      Last  : constant Natural := Text'Last;
      Count : Positive := 1;
      Blank : Natural;
   begin
      loop
         while First <= Last and then Text (First) = ' ' loop
            First := First + 1;
         end loop;
         exit when First > Last;
         Blank := Ada.Strings.Fixed.Index (Text (First .. Last), " ");
         if Count = Position then
            if Blank = 0 then
               return Text (First .. Last);
            else
               return Text (First .. Blank - 1);
            end if;
         end if;
         exit when Blank = 0;
         First := Blank + 1;
         Count := Count + 1;
      end loop;
      return "";
   end Word;
   --  The Position-th blank-separated word of a state file line:
   --  'C <channel> <level>' and 'S <option>' are read that way.

   --  Presets and solo options -------------------------------------------------
   --  A preset is one click for a whole panel; the spec states the shape
   --  of the three of them (Flat the same level on both channels, Loud
   --  both at the top, Vocal favoring the treble channel), not the
   --  levels, which are the application's.

   type Option_Array is array (Positive range <>) of SU.Unbounded_String;

   Preset_Flat  : constant Levels_Array := [others => Default_Level];
   Preset_Vocal : constant Levels_Array := [Bass => 3, Treble => 8];
   Preset_Loud  : constant Levels_Array := [others => Level_Range'Last];
   --  Vocal favors the treble channel: the pair 3 and 8 is this
   --  implementation's choice, the spec stating the favor only

   Preset_Options : constant Option_Array :=
     [SU.To_Unbounded_String ("Flat"),
      SU.To_Unbounded_String ("Vocal"),
      SU.To_Unbounded_String ("Loud")];

   Solo_Options : constant Option_Array :=
     [SU.To_Unbounded_String ("Bass"),
      SU.To_Unbounded_String ("Treble"),
      SU.To_Unbounded_String ("None")];

   function Matched_Preset return String is
     --  The preset the channels currently match, "" when a control
     --  moved them away from every one of them: exactly one option is
     --  the selected one, or none
   begin
      if Levels = Preset_Flat then
         return "Flat";
      elsif Levels = Preset_Vocal then
         return "Vocal";
      elsif Levels = Preset_Loud then
         return "Loud";
      end if;
      return "";
   end Matched_Preset;

   --  Persistence ---------------------------------------------------------------

   function Persist return Boolean is
      use Ada.Text_IO;
      File : File_Type;
   begin
      Create (File, Out_File, State_File_Name);
      for C in Channel_Kind loop
         Put_Line (File, "C " & Channel_Name (C) & " " & Image (Levels (C)));
      end loop;
      Put_Line (File, "S " & SU.To_String (Solo_Option));
      Close (File);
      return True;
   exception
      when others =>
         if Is_Open (File) then
            Close (File);
         end if;
         return False;
   end Persist;

   procedure Load_Model is
      use Ada.Text_IO;
      File : File_Type;
      Line : String (1 .. 256);
      Len  : Natural;
   begin
      if not Ada.Directories.Exists (State_File_Name) then
         return;
      end if;

      Open (File, In_File, State_File_Name);
      while not End_Of_File (File) loop
         Get_Line (File, Line, Len);
         declare
            Text : constant String := Line (Line'First .. Len);
         begin
            if Len > 0 and then Text (Text'First) = 'C' then
               for C in Channel_Kind loop
                  if Word (Text, 2) = Channel_Name (C) then
                     Levels (C) := Level_Range'Value (Word (Text, 3));
                  end if;
               end loop;
            elsif Len > 0 and then Text (Text'First) = 'S' then
               Solo_Option := SU.To_Unbounded_String (Word (Text, 2));
            end if;
         exception
            when Constraint_Error =>
               --  A corrupt line: the default it would have set holds,
               --  and the rest of the file still says what the last
               --  accepted model was
               null;
         end;
      end loop;
      Close (File);
   exception
      when Ada.Text_IO.Name_Error | Ada.Text_IO.Use_Error =>
         if Ada.Text_IO.Is_Open (File) then
            Close (File);
         end if;
   end Load_Model;

   --  Page rendering ------------------------------------------------------------

   function Page_Html return String is
      Buf : SU.Unbounded_String := SU.Null_Unbounded_String;

      procedure Put (Text : String) is
      begin
         SU.Append (Buf, Text);
      end Put;
   begin
      --  The window: one page, three horizontal bands
      Put ("<div id=""page"" class=""page"">");

      --  The channel row: the two regions side by side, Bass on the
      --  left, Treble on the right — each with its vertical Volume
      --  slider, its Level spinbutton and the level shown beside them
      Put ("<div id=""channels"" class=""channels"">");
      for C in Channel_Kind loop
         Put ("<div id=""region-" & Channel_Name (C) & """ class=""region"""
              & " role=""region"" aria-label=""" & Channel_Name (C) & """>");
         Put ("<span class=""region-name"">" & Channel_Name (C) & "</span>");

         --  The level is exposed twice, over one model value: the
         --  slider is the pointer and arrow-key projection (G085), the
         --  spinbutton the typed and stepped one (G090). Both are
         --  named by the label that precedes them, and the current
         --  level shows beside them, so the level needs no label of
         --  its own.
         Put ("<div class=""control-row"">");
         Put ("<span class=""field-name"">Volume</span>");
         Put ("<input type=""range"" class=""vertical"" role=""slider"""
              & " aria-label=""Volume"""
              & " min=""0"" max=""10"" step=""1"""
              & " value=""" & Image (Levels (C)) & """"
              & " id=""volume-" & Channel_Name (C) & """"
              & On ("oninput",
                    Call ("set", "'" & Channel_Name (C)
                          & "|'+encodeURIComponent(this.value)"))
              & ">");
         Put ("<span class=""channel-value"">" & Image (Levels (C))
              & "</span>");
         Put ("</div>");

         Put ("<div class=""control-row"">");
         Put ("<span class=""field-name"">Level</span>");
         Put ("<input type=""number"" role=""spinbutton"""
              & " aria-label=""Level"""
              & " min=""0"" max=""10"" step=""1"""
              & " value=""" & Image (Levels (C)) & """"
              & " id=""level-" & Channel_Name (C) & """"
              & On ("oninput",
                    Call ("set", "'" & Channel_Name (C)
                          & "|'+encodeURIComponent(this.value)"))
              & ">");
         Put ("</div>");

         Put ("</div>");
      end loop;
      Put ("</div>");

      --  The preset list: the choice list the spec names, its options
      --  setting both channels at once. Exactly one of them is the
      --  selected one: the preset the channels match, and none once a
      --  control moved them away from all three.
      Put ("<div id=""presets"" class=""presets"" role=""listbox"""
           & " aria-label=""Presets"">");
      for Option of Preset_Options loop
         declare
            Name : constant String := SU.To_String (Option);
         begin
            Put ("<div role=""option"" class=""option"""
                 & " aria-selected="""
                 & (if Name = Matched_Preset then "true" else "false")
                 & """"
                 & " tabindex=""0"" id=""preset-" & Name & """"
                 & On ("onclick",
                       Call ("preset", "encodeURIComponent('" & Name & "')"))
                 & ">" & Name & "</div>");
         end;
      end loop;
      Put ("</div>");

      --  The solo group: one exclusive choice over the two channels
      --  and their released state, the single value the model persists
      Put ("<div id=""solo"" class=""solo"" role=""radiogroup"""
           & " aria-label=""Solo"">");
      for Option of Solo_Options loop
         declare
            Name : constant String := SU.To_String (Option);
         begin
            Put ("<label class=""option"">"
                 & "<input type=""radio"" role=""radio"""
                 & " aria-label=""" & Name & """"
                 & " name=""solo"" value=""" & Name & """"
                 & " aria-checked="""
                 & (if SU.To_String (Solo_Option) = Solo_Name (Name)
                    then "true" else "false")
                 & """"
                 & On ("onchange",
                       Call ("solo", "encodeURIComponent('" & Name & "')"))
                 & ">"
                 & "<span>" & Name & "</span></label>");
         end;
      end loop;
      Put ("</div>");

      --  The Apply control: the only way to reach the model, since
      --  nothing is written before the confirmation is accepted
      Put ("<div class=""controls"">");
      Put ("<button type=""button"" id=""apply"""
           & On ("onclick", Call ("apply")) & ">Apply</button>");
      Put ("</div>");

      --  The status line: the last row of the window, the announced
      --  text's home
      Put ("<div id=""status"" class=""status"" role=""status"""
           & " aria-live=""polite"">" & Escaped (SU.To_String (Announced))
           & "</div>");

      --  The Confirm dialog: not part of the window — it opens above it
      --  when Apply is pressed, holding its OK and Cancel buttons
      if Confirm_Open then
         Put ("<div class=""dialog"" role=""dialog"" aria-label=""Confirm"">");
         Put ("<div class=""dialog-box"">");
         Put ("<span class=""dialog-text"">Apply the levels?</span>");
         Put ("<div class=""dialog-actions"">");
         Put ("<button type=""button"" id=""ok"""
              & On ("onclick", Call ("ok")) & ">OK</button>");
         Put ("<button type=""button"" id=""cancel"""
              & On ("onclick", Call ("cancel")) & ">Cancel</button>");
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

   procedure Announce (Text : String) is
   begin
      Announced := SU.To_Unbounded_String (Text);
   end Announce;
   --  The status line says what became of the last command: the
   --  confirmation's outcome ("Levels applied"), or the reason a change
   --  was refused ("Level out of range")

   procedure Changed is
   begin
      Refresh_All;
   end Changed;
   --  A model change, on every live page — one rendering each, and no
   --  disk write: the model reaches 'mixer.state' only when the
   --  confirmation is accepted (cf. Persistence)

   --  Commands ------------------------------------------------------------------
   --  One per control, applied on the model, then rendered.

   procedure Set_Channel (C : Channel_Kind; Value : String) is
   begin
      Set_Level (C, Level_Range'Value (Trimmed (Value)));
      Changed;
   exception
      when Constraint_Error =>
         --  Out of range, or not a level at all: refused before any
         --  confirmation opens, the model untouched, and the status
         --  line says why (the spec's Level section).
         Announce ("Level out of range");
         Changed;
   end Set_Channel;

   procedure Set_Preset (Option : String) is
   begin
      if Option = "Flat" then
         Levels := Preset_Flat;
      elsif Option = "Vocal" then
         Levels := Preset_Vocal;
      elsif Option = "Loud" then
         Levels := Preset_Loud;
      else
         return;
      end if;
      --  A preset is a change like any other: it opens no confirmation
      --  by itself, and reaches the disk through Apply
      Changed;
   end Set_Preset;

   procedure Set_Solo (Option : String) is
   begin
      for O of Solo_Options loop
         if SU.To_String (O) = Option then
            Solo_Option := SU.To_Unbounded_String (Solo_Name (Option));
            Changed;
            return;
         end if;
      end loop;
   end Set_Solo;
   --  One exclusive option is active: the model holds one value, and
   --  the page checks the one option that carries it

   procedure Ask_Confirmation is
   begin
      Confirm_Open := True;
      Changed;
   end Ask_Confirmation;

   procedure Accept_Changes is
   begin
      if not Confirm_Open then
         return;
      end if;
      Confirm_Open := False;
      if Persist then
         Announce ("Levels applied");
      else
         --  The change stands in the model and on the page: only its
         --  persistence failed, and the status line says so
         Announce ("Cannot write " & State_File_Name);
      end if;
      Changed;
   end Accept_Changes;

   procedure Cancel_Changes is
   begin
      Confirm_Open := False;
      --  Nothing is undone: the model is the last accepted one, and the
      --  unconfirmed changes on the page are simply not written
      Changed;
   end Cancel_Changes;

   --  Page messages ---------------------------------------------------------------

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
         if Act = "set" then
            declare
               Channel : constant String := Field (Arg, 1);
            begin
               for C in Channel_Kind loop
                  if Channel = Channel_Name (C) then
                     Set_Channel (C, Field (Arg, 2));
                  end if;
               end loop;
            end;
         elsif Act = "preset" then
            Set_Preset (Field (Arg, 1));
         elsif Act = "solo" then
            Set_Solo (Field (Arg, 1));
         elsif Act = "apply" then
            Ask_Confirmation;
         elsif Act = "ok" then
            Accept_Changes;
         elsif Act = "cancel" then
            Cancel_Changes;
         end if;
      exception
         when others =>
            --  A message the page could not complete: keep serving, a
            --  failed step is more useful than a dead server.
            null;
      end;
      Lock.Release;
   end On_View_Message;

   --  Connection -----------------------------------------------------------------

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
            "mixer (web): too many open pages, this one is not tracked");
      end if;

      --  The page is already in the browser (cf. html/boot.html): its
      --  root is empty, and this view fills it — from here on, the
      --  controls exist and the messages they send can be delivered.
      D.Root.Attach (D.Conn, "app");
      D.Uid := SU.To_Unbounded_String (Img (Natural (D.Root.Unique_ID)));
      --  The message header of this page's controls: gnoga's own
      --  "<unique id>", so that a message finds this root.
      D.Root.On_Message_Handler (On_View_Message'Unrestricted_Access);

      Lock.Seize;
      begin
         --  The page learns its own message header, then receives the
         --  rendering: the controls are live from the very first one.
         Gnoga.Server.Connection.Execute_Script
           (D.Conn, UTF ("CTL='" & SU.To_String (D.Uid) & "';"));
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

   --  Serving ---------------------------------------------------------------------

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
   Load_Model;

   Gnoga.Application.Title ("Mixer");
   --  The page title: the spec's window name (G005 maps the window to
   --  the page and its document for the Web backend).

   Ada.Text_IO.Put_Line
     (Ada.Text_IO.Standard_Error,
      "mixer (web): serving on http://127.0.0.1:" & Server_Port);
   --  On the error output: the serving url is a status line, not a
   --  result — a scenario's captured standard output stays clean.

   Gnoga.Application.Multi_Connect.Initialize
     (Event   => On_Connect'Unrestricted_Access,
      Host    => "127.0.0.1",
      Port    => 8080,
      Verbose => False);
   Gnoga.Application.Multi_Connect.Message_Loop;

end Mixer;
