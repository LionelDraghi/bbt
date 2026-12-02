-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-- -----------------------------------------------------------------------------
--  GTK 4 implementation of the Mixer witness app (cf. the behavior
--  spec in Apps/Mixer/Mixer.md). Gtk.Main.Init first, an explicit
--  window presentation, and the event loop pumped with
--  Main_Context_Iteration.
--
--  Widget naming contract (cf. the spec's widget table): the visible
--  text and the accessible name are the same, and both are set
--  explicitly, so that scenarios resolve every control by role +
--  accessible name, independently from the GTK name propagation
--  defaults.
--
--    window "Mixer"          the app's only window
--    slider "Volume"         a channel level, the pointer and
--                            arrow-key projection (G085)
--    spinbutton "Level"      the same model value, the typed and
--                            stepped one (G090)
--    listbox "Presets"       a whole-panel choice, its options "Flat",
--                            "Vocal" and "Loud" (an option's selected
--                            state is the one the channels match)
--    button "Apply"          the change is applied through it
--    dialog "Confirm"        created by the press, with its own
--                            "OK" and "Cancel" buttons
--
--  Implemented so far: the window, the Apply control and the Confirm
--  dialog (increment 1), then the two channels' valued widgets
--  (increments 2 and 3), then the preset list. Each channel carries its
--  Volume slider, a
--  vertical GtkScale over its level, and its Level spinbutton, a
--  GtkSpinButton over the same adjustment: one model value, two
--  projections — the slider is the pointer one, the spinbutton the
--  typed and stepped one. The spinbutton's increment and decrement are
--  exposed as the application's own actions ("spin.increment",
--  "spin.decrement" on the channel's column — the same carrier as a
--  submit, G035) so that the backend's semantic step presses them and
--  the widget keeps its own arithmetic.
--
--  The preset list is the spec's choice list: one click for a whole
--  panel, and exactly one option selected — the preset the channels
--  currently match, and none once a control moved them away from all
--  three. A preset is a change like any other: it opens no
--  confirmation by itself and reaches the persisted model through
--  Apply.
--
--  The model (two channels, a level 0 to 10, a mute flag, an exclusive
--  solo option) is persisted on confirmation; its remaining widgets —
--  the mute toggle, the solo group and the status line — arrive with
--  the vocabulary that can address them (G045, G040, cf. the spec).
--
--  Persistence: 'mixer.state' in the current directory, written when
--  the confirmation is accepted and never on exit, so that an
--  unconfirmed change is lost: one 'C <channel> <level>' line per
--  channel, an 'M <channel>' line per muted channel, and one
--  'S <option>' line for the solo option.
-- -----------------------------------------------------------------------------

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
use type Glib.Gdouble;

with Gtk.Adjustment;
with Gtk.Box;
with Gtk.Button;
with Gtk.Dialog;
with Gtk.Enums;
with Gtk.Frame;
with Gtk.Label;
with Gtk.List_Box;
with Gtk.List_Box_Row;
with Gtk.Main;
with Gtk.Scale;
with Gtk.Spin_Button;
with Gtk.Widget;
with Gtk.Window;

procedure Mixer is

   --  Model ------------------------------------------------------------------

   type Channel_Kind is (Bass, Treble);

   type Level_Range is range 0 .. 10;

   type Solo_Option is (None, Bass, Treble);

   use type Gtk.Dialog.Gtk_Response_Type;
   --  The dialog response constants are compared with "=".

   use type Gtk.List_Box_Row.Gtk_List_Box_Row;
   --  The row-selected signal hands the row as an anonymous access,
   --  compared with the named one the option table holds.

   Default_Level : constant Level_Range := 5;
   --  The level of a fresh channel, and the one the Flat preset sets.

   type Levels_Array is array (Channel_Kind) of Level_Range;

   Level : Levels_Array := [others => Default_Level];
   --  The channel levels, set by the slider or the spinbutton of the
   --  channel: one value per channel, the two widgets of a channel are
   --  its two projections.

   type Preset_Kind is (Flat, Vocal, Loud);
   --  The spec's three presets: one click for a whole panel. The spec
   --  states their shape (Flat the same level on both channels, Vocal
   --  favoring the treble one, Loud both at the top), not their levels,
   --  which are the application's.

   function Preset_Name (P : Preset_Kind) return String is
     (case P is
         when Flat  => "Flat",
         when Vocal => "Vocal",
         when Loud  => "Loud");

   Preset_Levels : constant array (Preset_Kind) of Levels_Array :=
     [Flat  => [others => Default_Level],
      Vocal => [Bass => 3, Treble => 8],
      Loud  => [others => Level_Range'Last]];
   --  Vocal favors the treble channel: the pair 3 and 8 is this
   --  implementation's choice, the spec stating the favor only.

   function Matching_Preset (P : out Preset_Kind) return Boolean is
      --  The preset the channels currently match: exactly one option is
      --  the selected one, and none once a control moved them away from
      --  all three.
   begin
      for Candidate in Preset_Kind loop
         if Level = Preset_Levels (Candidate) then
            P := Candidate;
            return True;
         end if;
      end loop;
      return False;
   end Matching_Preset;

   Muted : array (Channel_Kind) of Boolean := [others => False];
   --  The mute flag of each channel, independent of the other.

   Solo : Solo_Option := None;
   --  The soloed channel, None when the option is released.

   State_File_Name : constant String := "mixer.state";

   Quit_Requested : Boolean := False;

   --  Names used in the state file -------------------------------------------

   function Channel_Name (C : Channel_Kind) return String is
     (case C is
        when Bass   => "Bass",
        when Treble => "Treble");

   function Solo_Name (Option : Solo_Option) return String is
     (case Option is
        when None   => "none",
        when Bass   => "Bass",
        when Treble => "Treble");

   function Image (L : Level_Range) return String is
      S : constant String := Level_Range'Image (L);
   begin
      --  Ada 2022 spells a scalar image without a leading space, the
      --  older rule with one: the trimmed form is the file format.
      if S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Image;

   --  Persistence -------------------------------------------------------------

   procedure Save_Model is
      use Ada.Text_IO;
      File : File_Type;
   begin
      Create (File, Out_File, State_File_Name);
      for C in Channel_Kind loop
         Put_Line (File, "C " & Channel_Name (C) & " " & Image (Level (C)));
      end loop;
      for C in Channel_Kind loop
         if Muted (C) then
            Put_Line (File, "M " & Channel_Name (C));
         end if;
      end loop;
      Put_Line (File, "S " & Solo_Name (Solo));
      Close (File);
   exception
      when others =>
         if Is_Open (File) then
            Close (File);
         end if;
         raise;
   end Save_Model;

   --  View --------------------------------------------------------------------

   Win          : Gtk.Window.Gtk_Window;
   Main_Box     : Gtk.Box.Gtk_Box;
   Apply_Button : Gtk.Button.Gtk_Button;
   Confirm      : Gtk.Dialog.Gtk_Dialog;
   Confirm_Open : Boolean := False;

   --  The Level spinbutton of each channel (G090): the semantic step
   --  presses the widget's own arithmetic, so the handlers below reach
   --  it through this table, one entry per channel.
   Spin : array (Channel_Kind) of Gtk.Spin_Button.Gtk_Spin_Button;

   --  The adjustment each channel's slider and its spinbutton share: the
   --  model of the level, and what a preset sets.
   Adj : array (Channel_Kind) of Gtk.Adjustment.Gtk_Adjustment;

   --  The preset list and its rows, in the spec's order.
   Presets_Box : Gtk.List_Box.Gtk_List_Box;
   Preset_Rows : array (Preset_Kind) of Gtk.List_Box_Row.Gtk_List_Box_Row;

   Syncing : Boolean := False;
   --  Set while the application itself moves a value or a selection: the
   --  handlers below are the user's reaction only.

   procedure Sync_Presets is
      --  Exactly one option is the selected one: the preset the
      --  channels currently match, and none when a control moved them
      --  away from all three.
      Match : Preset_Kind;
   begin
      Syncing := True;
      Presets_Box.Unselect_All;
      if Matching_Preset (Match) then
         Presets_Box.Select_Row (Preset_Rows (Match));
      end if;
      Syncing := False;
   end Sync_Presets;

   procedure Apply_Preset (P : Preset_Kind) is
      --  One click for a whole panel: both levels at once, through the
      --  adjustments the two projections share, so the sliders and the
      --  spinbuttons follow.
   begin
      Syncing := True;
      for C in Channel_Kind loop
         Adj (C).Set_Value (Glib.Gdouble (Preset_Levels (P) (C)));
      end loop;
      Syncing := False;
      Sync_Presets;
   end Apply_Preset;

   procedure On_Preset_Selected
     (Self : access Gtk.List_Box.Gtk_List_Box_Record'Class;
      Row  : access Gtk.List_Box_Row.Gtk_List_Box_Row_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      --  A move of the user's, never the selection this application
      --  keeps in step with the channels
      if Syncing or else Row = null then
         return;
      end if;
      for P in Preset_Kind loop
         if Gtk.List_Box_Row.Gtk_List_Box_Row (Row) = Preset_Rows (P) then
            Apply_Preset (P);
            return;
         end if;
      end loop;
   end On_Preset_Selected;

   --  The row's own action, the carrier a press reaches (G020): the
   --  same shape as the spinbutton's increment, one handler per
   --  preset, since the action carries no parameter of its own.

   generic
      Preset : Preset_Kind;
   procedure On_Preset_Action
     (Self      : access Glib.Object.GObject_Record'Class;
      Parameter : Glib.Variant.Gvariant);

   procedure On_Preset_Action
     (Self      : access Glib.Object.GObject_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Self, Parameter);
   begin
      Apply_Preset (Preset);
   end On_Preset_Action;

   procedure On_Flat_Action  is new On_Preset_Action (Flat);
   procedure On_Vocal_Action is new On_Preset_Action (Vocal);
   procedure On_Loud_Action  is new On_Preset_Action (Loud);

   Preset_Actions : constant array (Preset_Kind) of
     Glib.Simple_Action.Cb_GObject_Gvariant_Or_Null_Void :=
       [Flat  => On_Flat_Action'Unrestricted_Access,
        Vocal => On_Vocal_Action'Unrestricted_Access,
        Loud  => On_Loud_Action'Unrestricted_Access];

   --  The Volume slider of a channel (G085): the handler below keeps
   --  the model in step with the slider, whatever moved it (pointer,
   --  arrow keys, the backend's Value interface set) — the value shows
   --  on the control itself, the level needs no label of its own.
   --
   --  One handler per channel: the widget carries no channel, the
   --  handler is the one that knows which model value it feeds.

   procedure On_Bass_Value_Changed
     (Self : access Gtk.Adjustment.Gtk_Adjustment_Record'Class)
   is
      Value : constant Glib.Gdouble := Self.Get_Value;
   begin
      Level (Bass) := Level_Range (Value);
      if not Syncing then
         Sync_Presets;
      end if;
   end On_Bass_Value_Changed;

   procedure On_Treble_Value_Changed
     (Self : access Gtk.Adjustment.Gtk_Adjustment_Record'Class)
   is
      Value : constant Glib.Gdouble := Self.Get_Value;
   begin
      Level (Treble) := Level_Range (Value);
      if not Syncing then
         Sync_Presets;
      end if;
   end On_Treble_Value_Changed;

   --  The semantic stepping of the Level spinbutton (G090): the
   --  widget's own arithmetic — one step of its adjustment, whose
   --  step increment is 1 — never an absolute value set. The backend
   --  presses these actions (the same DoAction carrier as a press or
   --  a submit); the value-changed emission is the app's reaction.
   procedure On_Bass_Increment
     (Self      : access Glib.Object.GObject_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Self, Parameter);
   begin
      Spin (Bass).Spin
        (Gtk.Spin_Button.Spin_Step_Forward, 1.0);
   end On_Bass_Increment;

   procedure On_Bass_Decrement
     (Self      : access Glib.Object.GObject_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Self, Parameter);
   begin
      Spin (Bass).Spin
        (Gtk.Spin_Button.Spin_Step_Backward, 1.0);
   end On_Bass_Decrement;

   procedure On_Treble_Increment
     (Self      : access Glib.Object.GObject_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Self, Parameter);
   begin
      Spin (Treble).Spin
        (Gtk.Spin_Button.Spin_Step_Forward, 1.0);
   end On_Treble_Increment;

   procedure On_Treble_Decrement
     (Self      : access Glib.Object.GObject_Record'Class;
      Parameter : Glib.Variant.Gvariant)
   is
      pragma Unreferenced (Self, Parameter);
   begin
      Spin (Treble).Spin
        (Gtk.Spin_Button.Spin_Step_Backward, 1.0);
   end On_Treble_Decrement;

   --  Accessible names --------------------------------------------------------
   --  GTK 4 does not propagate a widget's visible text as the
   --  accessible name of every control, so the naming contract is set
   --  explicitly, with gtk_accessible_update_property. That C function
   --  is variadic; GNAT accepts to import it with its fixed prefix: the
   --  string value, then the -1 list terminator.

   procedure Set_Accessible_Name
     (Wg   : not null access Gtk.Widget.Gtk_Widget_Record'Class;
      Name : String)
   is
      Prop_Label : constant Interfaces.C.int := 4;
      --  GTK_ACCESSIBLE_PROPERTY_LABEL (enum order checked in the
      --  GtkAda binding).

      procedure G_Accessible_Update_Property
        (Self     : System.Address;
         Property : Interfaces.C.int;
         Text     : Interfaces.C.Strings.chars_ptr;
         List_End : Interfaces.C.int);
      pragma Import (C, G_Accessible_Update_Property,
                        "gtk_accessible_update_property");

   begin
      G_Accessible_Update_Property
        (Glib.Object.Get_Object (Wg.all'Access),
         Prop_Label,
         Interfaces.C.Strings.New_String (Name),
         Interfaces.C.int (-1));
   end Set_Accessible_Name;

   --  A channel column --------------------------------------------------------
   --  The spec's layout: the two regions side by side, each with its
   --  Volume slider, its Level spinbutton and the level shown beside
   --  it. Both channels are built by the same code, once each; the
   --  handlers are the caller's, one set per channel.

   procedure Build_Channel
     (Parent    : Gtk.Box.Gtk_Box;
      C         : Channel_Kind;
      Changed   : Gtk.Adjustment.Cb_Gtk_Adjustment_Void;
      Increment : Glib.Simple_Action.Cb_GObject_Gvariant_Or_Null_Void;
      Decrement : Glib.Simple_Action.Cb_GObject_Gvariant_Or_Null_Void)
   is
      Column        : Gtk.Box.Gtk_Box;
      Region        : Gtk.Frame.Gtk_Frame;
      Volume_Label  : Gtk.Label.Gtk_Label;
      Level_Label   : Gtk.Label.Gtk_Label;
      Volume_Slider : Gtk.Scale.Gtk_Scale;
      Adjustment    : Gtk.Adjustment.Gtk_Adjustment;
      --  The actions take no parameter: a null variant type, the same
      --  as the witness ToDoMVC's actions
      No_Param      : constant Glib.Variant.Gvariant_Type := null;
      Inc_Action    : Glib.Simple_Action.Gsimple_Action;
      Dec_Action    : Glib.Simple_Action.Gsimple_Action;
      Spin_Group    : Glib.Simple_Action_Group.Gsimple_Action_Group;
   begin
      --  The column is the spec's region: a named section holding a
      --  channel's controls. GTK 4 has no ARIA REGION widget — a
      --  plain box is a nameless PANEL — so the region is a GtkFrame,
      --  the widget whose accessible role is GROUP: AT-SPI exposes it
      --  as a `grouping`, named after the frame label, which is the
      --  channel's name. The label is centered, so that it reads as
      --  the title of the controls under it, the way the spec draws
      --  the region.
      Gtk.Frame.Gtk_New (Region, Channel_Name (C));
      Region.Set_Label_Align (0.5);
      Set_Accessible_Name (Region, Channel_Name (C));
      Gtk.Box.Gtk_New (Column, Gtk.Enums.Orientation_Vertical, 6);
      Column.Set_Hexpand (True);
      Region.Set_Child (Column);

      --  The slider is named by the label that precedes it in tree
      --  order (its accessible name is set explicitly as well, cf.
      --  Set_Accessible_Name): a valued widget carries no text of its
      --  own.
      Gtk.Label.Gtk_New (Volume_Label, "Volume");
      Volume_Label.Set_Halign (Gtk.Enums.Align_Center);
      Column.Append (Volume_Label);

      --  The adjustment is the model of the level: a change from any
      --  tier — pointer, arrow keys, the backend's Value interface
      --  set — runs the channel's handler.
      Gtk.Adjustment.Gtk_New
        (Adjustment,
         Glib.Gdouble (Level (C)), 0.0, 10.0, 1.0, 1.0);
      --  A preset sets the level through this adjustment, so the two
      --  projections of the channel follow the one click
      Adj (C) := Adjustment;
      Gtk.Scale.Gtk_New
        (Volume_Slider,
         Gtk.Enums.Orientation_Vertical, Adjustment);
      Set_Accessible_Name (Volume_Slider, "Volume");
      Volume_Slider.Set_Halign (Gtk.Enums.Align_Center);
      --  A mixing table's fader: vertical, the graduations marking the
      --  scale from 0 to 10 to the left of the control, the current
      --  value beside it, on the right — the spec's Level section, no
      --  label of its own beyond the region's name.
      Volume_Slider.Set_Draw_Value (True);
      Volume_Slider.Set_Value_Pos (Gtk.Enums.Pos_Right);
      for M in Level_Range loop
         Volume_Slider.Add_Mark
           (Glib.Gdouble (M), Gtk.Enums.Pos_Left, Image (M));
      end loop;
      Adjustment.On_Value_Changed (Changed);
      Column.Append (Volume_Slider);

      Gtk.Label.Gtk_New (Level_Label, "Level");
      Level_Label.Set_Halign (Gtk.Enums.Align_Center);
      Column.Append (Level_Label);

      --  The Level spinbutton (G090): the typed and stepped projection
      --  of the same model value, sharing the slider's adjustment.
      Gtk.Spin_Button.Gtk_New
        (Spin (C), Adjustment, 1.0, 0);
      Set_Accessible_Name (Spin (C), "Level");
      Spin (C).Set_Halign (Gtk.Enums.Align_Center);
      Column.Append (Spin (C));

      --  Its increment and decrement are the application's own
      --  actions, exposed on the channel's column for the backend's
      --  semantic step — the same carrier as a submit (G035) or a
      --  press (G020).
      Glib.Simple_Action.G_New (Inc_Action, "increment", No_Param);
      Inc_Action.On_Activate (Increment, Win);
      Glib.Simple_Action.G_New (Dec_Action, "decrement", No_Param);
      Dec_Action.On_Activate (Decrement, Win);
      Glib.Simple_Action_Group.G_New (Spin_Group);
      Spin_Group.Add_Action
        (Glib.Simple_Action.Implements_Gaction.To_Interface (Inc_Action));
      Spin_Group.Add_Action
        (Glib.Simple_Action.Implements_Gaction.To_Interface (Dec_Action));
      Column.Insert_Action_Group
        ("spin",
         Glib.Simple_Action_Group.Implements_Gaction_Group.
           To_Interface (Spin_Group));

      Parent.Append (Region);
   end Build_Channel;

   --  Confirmation ------------------------------------------------------------

   procedure On_Confirm_Response
     (Self        : access Gtk.Dialog.Gtk_Dialog_Record'Class;
      Response_Id : Gtk.Dialog.Gtk_Response_Type)
   is
      pragma Unreferenced (Self);
   begin
      --  Only the accepted change is written: Cancel, Escape and the
      --  window close all leave the model as it was.
      if Response_Id = Gtk.Dialog.Gtk_Response_OK then
         Save_Model;
      end if;
      Confirm_Open := False;
      Confirm.Destroy;
   end On_Confirm_Response;

   procedure On_Cancel_Clicked
     (Self : access Gtk.Button.Gtk_Button_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      Confirm.Response (Gtk.Dialog.Gtk_Response_Cancel);
   end On_Cancel_Clicked;

   procedure On_Ok_Clicked
     (Self : access Gtk.Button.Gtk_Button_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      Confirm.Response (Gtk.Dialog.Gtk_Response_OK);
   end On_Ok_Clicked;

   procedure Open_Confirmation is
      Content : Gtk.Box.Gtk_Box;
      Buttons : Gtk.Box.Gtk_Box;
      Area    : Gtk.Box.Gtk_Box;
      Message : Gtk.Label.Gtk_Label;
      Ok_Button : Gtk.Button.Gtk_Button;
      Cancel_Button : Gtk.Button.Gtk_Button;
   begin
      --  A fresh dialog per press: the step "the dialog appears" is a
      --  creation, not a previously hidden window (G025 makes the
      --  appearance asynchronous, the backend waits for it).
      Gtk.Dialog.Gtk_New (Confirm);
      Confirm.Set_Title ("Confirm");
      Set_Accessible_Name (Confirm, "Confirm");
      Confirm.Set_Modal (True);
      Confirm.Set_Transient_For (Win);
      Confirm.Set_Default_Size (280, 120);
      Area := Confirm.Get_Content_Area;

      Gtk.Box.Gtk_New (Content, Gtk.Enums.Orientation_Vertical, 12);
      Content.Set_Margin_Start (12);
      Content.Set_Margin_End (12);
      Content.Set_Margin_Top (12);
      Content.Set_Margin_Bottom (12);

      Gtk.Label.Gtk_New (Message, "Apply the levels?");
      Message.Set_Halign (Gtk.Enums.Align_Start);
      Content.Append (Message);

      Gtk.Box.Gtk_New (Buttons, Gtk.Enums.Orientation_Horizontal, 6);
      Buttons.Set_Halign (Gtk.Enums.Align_End);
      Content.Append (Buttons);

      Gtk.Button.Gtk_New (Cancel_Button, "Cancel");
      Set_Accessible_Name (Cancel_Button, "Cancel");
      Buttons.Append (Cancel_Button);
      Cancel_Button.On_Clicked (On_Cancel_Clicked'Unrestricted_Access);

      Gtk.Button.Gtk_New (Ok_Button, "OK");
      Set_Accessible_Name (Ok_Button, "OK");
      Buttons.Append (Ok_Button);
      Ok_Button.On_Clicked (On_Ok_Clicked'Unrestricted_Access);

      Area.Append (Content);
      Confirm.On_Response (On_Confirm_Response'Unrestricted_Access);

      Confirm_Open := True;
      Confirm.Present;
   end Open_Confirmation;

   procedure On_Apply_Clicked
     (Self : access Gtk.Button.Gtk_Button_Record'Class)
   is
      pragma Unreferenced (Self);
   begin
      if not Confirm_Open then
         Open_Confirmation;
      end if;
   end On_Apply_Clicked;

   --  Window ------------------------------------------------------------------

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

   --  Main --------------------------------------------------------------------

   Ignored : Boolean;

begin
   Gtk.Main.Init;

   Gtk.Window.Gtk_New (Win);
   Win.Set_Title ("Mixer");
   Set_Accessible_Name (Win, "Mixer");
   Win.Set_Default_Size (420, 520);

   Gtk.Box.Gtk_New (Main_Box, Gtk.Enums.Orientation_Vertical, 12);
   Main_Box.Set_Margin_Start (12);
   Main_Box.Set_Margin_End (12);
   Main_Box.Set_Margin_Top (12);
   Main_Box.Set_Margin_Bottom (12);
   Win.Set_Child (Main_Box);

   --  The channels, side by side (the spec's layout): the two regions
   --  the same in every implementation — Bass on the left, Treble on
   --  the right. The preset list, the solo group and the status line
   --  join them when their vocabulary lands (G045, G040).
   declare
      Channels_Box : Gtk.Box.Gtk_Box;
   begin
      Gtk.Box.Gtk_New (Channels_Box, Gtk.Enums.Orientation_Horizontal, 24);
      Build_Channel
        (Channels_Box, Bass,
         On_Bass_Value_Changed'Unrestricted_Access,
         On_Bass_Increment'Unrestricted_Access,
         On_Bass_Decrement'Unrestricted_Access);
      Build_Channel
        (Channels_Box, Treble,
         On_Treble_Value_Changed'Unrestricted_Access,
         On_Treble_Increment'Unrestricted_Access,
         On_Treble_Decrement'Unrestricted_Access);
      Main_Box.Append (Channels_Box);
   end;

   --  The preset list: the spec's choice list under the channel row,
   --  one option per preset, exactly one of them selected — the one the
   --  channels match, and none once a control moved them away.
   Gtk.List_Box.Gtk_New (Presets_Box);
   Set_Accessible_Name (Presets_Box, "Presets");
   Presets_Box.Set_Selection_Mode (Gtk.Enums.Selection_Single);
   Presets_Box.Set_Halign (Gtk.Enums.Align_Start);
   declare
      Option_Label : Gtk.Label.Gtk_Label;
      Select_Action : Glib.Simple_Action.Gsimple_Action;
      Row_Group     : Glib.Simple_Action_Group.Gsimple_Action_Group;
      No_Param      : constant Glib.Variant.Gvariant_Type := null;
   begin
      for P in Preset_Kind loop
         Gtk.List_Box_Row.Gtk_New (Preset_Rows (P));
         Gtk.Label.Gtk_New (Option_Label, Preset_Name (P));
         Option_Label.Set_Halign (Gtk.Enums.Align_Start);
         Preset_Rows (P).Set_Child (Option_Label);
         Set_Accessible_Name (Preset_Rows (P), Preset_Name (P));
         --  The press a scenario states: the row exposes the
         --  application's own action, never a synthesized click — a
         --  GtkListBoxRow carries no AT-SPI action of its own
         Glib.Simple_Action.G_New (Select_Action, "select", No_Param);
         Select_Action.On_Activate (Preset_Actions (P), Win);
         Glib.Simple_Action_Group.G_New (Row_Group);
         Row_Group.Add_Action
           (Glib.Simple_Action.Implements_Gaction.To_Interface
              (Select_Action));
         Preset_Rows (P).Insert_Action_Group
           ("preset",
            Glib.Simple_Action_Group.Implements_Gaction_Group.To_Interface
              (Row_Group));
         Presets_Box.Append (Preset_Rows (P));
      end loop;
   end;
   Presets_Box.On_Row_Selected (On_Preset_Selected'Unrestricted_Access);
   Main_Box.Append (Presets_Box);

   --  The list opens on the preset a fresh app matches, which is where
   --  the selection belongs before any move
   Sync_Presets;

   Gtk.Button.Gtk_New (Apply_Button, "Apply");
   Set_Accessible_Name (Apply_Button, "Apply");
   Apply_Button.Set_Halign (Gtk.Enums.Align_End);
   Main_Box.Append (Apply_Button);
   Apply_Button.On_Clicked (On_Apply_Clicked'Unrestricted_Access);

   Win.On_Close_Request (On_Close_Request'Unrestricted_Access);
   Win.On_Destroy (On_Window_Destroy'Unrestricted_Access);

   Win.Set_Visible (True);
   Win.Present;

   while not Quit_Requested loop
      declare
         Pending : constant Boolean :=
           Glib.Main.Main_Context_Iteration (May_Block => False);
         pragma Unreferenced (Pending);
      begin
         delay 0.02;
      end;
   end loop;
end Mixer;
