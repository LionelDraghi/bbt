-----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-----------------------------------------------------------------------------
--  Adi2 implementation of the Mixer witness app (cf. the behavior spec
--  in Apps/Mixer/Mixer.md), symmetric to the GTK 4 and Web ones
--  (../gtk4/src/mixer.adb, ../web/src/mixer.adb): same model, same
--  widget naming contract, same storage format, driven by the Adi2
--  development bridge instead of AT-SPI or the webdriver.
--
--  The model: two channels, Bass and Treble, one level 0..10 each — the
--  fresh app holds both at level 5, unmuted, with "None" soloed, and an
--  empty status. The level is exposed twice, as a slider and as a
--  value input, over the same model value: the slider is the pointer
--  and arrow-key projection, the value input the typed and stepped
--  one, and neither carries a text of its own — each is named by the
--  label that precedes it in tree order ("Volume", "Level"), the
--  convention the bridge imposes. The current level shows beside the
--  slider, so the slider's graduations need no label of their own.
--  Each channel's mute is the toolkit's switch, named by its label.
--
--  Widget naming, per the conventions the bridge allows (it serializes
--  the widget's own text and its overlay label apart): the window is
--  the root widget's own label, each region carries its channel's name,
--  and the dialog is named "Confirm" with its OK and Cancel buttons.
--
--  Nothing reaches mixer.state before the confirmation is accepted:
--  Apply opens Confirm, and only its OK writes the model. Cancel
--  closes the dialog and leaves the persisted state as it was.
--
--  Probe activation: the bridge is a development-profile build of
--  Adi2. This application calls Adi.MCP.Initialize, a no-op in
--  validation and release builds, which compile the documented stub.
-----------------------------------------------------------------------------

pragma Ada_2022;

with Adi.App;
with Adi.CSS_Styles;              use Adi.CSS_Styles;
with Adi.Layout_Util;
with Adi.MCP;
with Adi.Widget;                  use Adi.Widget;
with Adi.Widget.Box;              use Adi.Widget.Box;
with Adi.Widget.Button;           use Adi.Widget.Button;
with Adi.Widget.Button.Switch;
with Adi.Widget.Dialog;
with Adi.Widget.Integer_Slider;
with Adi.Widget.Integer_Value_Input;
with Adi.Widget.Label;            use Adi.Widget.Label;
with Adi.Widget_Styles;           use Adi.Widget_Styles;
with Adi.Window;                  use Adi.Window;

with Mixer_Model;                 use Mixer_Model;
with Mixer_Store;

procedure Mixer is

   package Sliders is new Adi.Widget.Integer_Slider (Level_Range);
   package Inputs is new Adi.Widget.Integer_Value_Input (Level_Range);

   --  Palette: a sober light theme. The two channels are told apart by
   --  colour (blue Bass, green Treble), and the status line is drawn
   --  sunken — a darker panel under a darker top edge — so that it
   --  reads as the bottom band of the window even when it has nothing
   --  to announce.

   Canvas     : constant Color_Value := RGB (250, 250, 250);
   Panel      : constant Color_Value := RGB (238, 240, 243);
   Field_Bg   : constant Color_Value := RGB (255, 255, 255);
   Ink        : constant Color_Value := RGB (33, 37, 41);
   Ink_Dim    : constant Color_Value := RGB (108, 117, 125);
   Edge       : constant Color_Value := RGB (206, 212, 218);
   Bass_Ink   : constant Color_Value := RGB (25, 90, 200);
   Treble_Ink : constant Color_Value := RGB (32, 122, 60);
   Sunken     : constant Color_Value := RGB (228, 231, 235);
   Sunken_Top : constant Color_Value := RGB (176, 183, 191);
   Sunken_Lit : constant Color_Value := RGB (255, 255, 255);

   function Channel_Tint (C : Channel_Kind) return Color_Value is
     (case C is
         when Bass   => Bass_Ink,
         when Treble => Treble_Ink);

   App         : Adi.App.App;
   Live_Window : Window_Handle := Null_Window_Handle;

   Root      : Adi.Widget.Box.Box_Handle;
   Channels  : Adi.Widget.Box.Box_Handle;
   Apply_Row : Adi.Widget.Box.Box_Handle;
   Apply_Btn : Button_Handle;
   Status_Bar  : Adi.Widget.Box.Box_Handle;
   Status_Line : Label_Handle;

   Confirm : Adi.Widget.Dialog.Dialog_Handle :=
     Adi.Widget.Dialog.Null_Dialog_Handle;

   --  One channel's widgets, in tree order: the region, its title, the
   --  "Volume" label that names the slider, the slider, the level
   --  readout, the "Level" label that names the value input, the input
   --  itself, then the "Mute" label and the toggle it names
   type Channel_View is record
      Section      : Adi.Widget.Box.Box_Handle := Null_Box_Handle;
      Title        : Label_Handle := Null_Label_Handle;
      Volume_Label : Label_Handle := Null_Label_Handle;
      Slider       : Sliders.Slider_Handle := Sliders.Null_Slider_Handle;
      Readout      : Label_Handle := Null_Label_Handle;
      Level_Label  : Label_Handle := Null_Label_Handle;
      Field        : Inputs.Value_Input_Handle :=
        Inputs.Null_Value_Input_Handle;
      Mute_Label   : Label_Handle := Null_Label_Handle;
      Mute         : Adi.Widget.Button.Switch.Switch_Handle :=
        Adi.Widget.Button.Switch.Null_Switch_Handle;
   end record;

   Views : array (Channel_Kind) of Channel_View;

   Refreshing : Boolean := False;

   --  Styles ----------------------------------------------------------------

   function Styled (Rules : Style_Rules) return Widget_Style is
     (Adi.Widget_Styles.Create.Base (Rules).Build);
   --  The interned style of a rule set, for the part-style arrays that
   --  name a style per part rather than dress a widget handle

   procedure Set_Dress
     (H : Widget_Handle;
      P : Part_Kind;
      Base, Hover, Press, Focus : Style_Rules) is
   begin
      Set_Part_Style
        (H, P,
         Create.Base (Base).On_Hover (Hover).On_Press (Press)
                    .On_Focus (Focus).Build);
   end Set_Dress;

   function Surface (Background : Color_Value) return Style_Rules is
     (Empty_Style with Delta
        Background_Color => Opt_Bg_Color.Val (Background),
        Border_Width     => [others => Opt_Length.Val (Px (1.0))],
        Border_Color     => [others => Opt_Edge_Color.Val (Edge)],
        Border_Radius    => [others => Opt_Length.Val (Px (6.0))],
        Padding          => [others => Opt_Length.Val (Px (8.0))],
        Gap              => Opt_Gap.Val (Gap (Px (8.0))));

   function Row_Style return Style_Rules is
     (Empty_Style with Delta
        Display        => Opt_Display.Val (Flex),
        Flex_Direction => Opt_Flex_Dir.Val (Adi.CSS_Styles.Row),
        Align_Items    => Opt_Align_Items.Val (Center),
        Justify_Content => Opt_Justify.Val (Center),
        Flex_Shrink    => Opt_Flex_Shrink.Val (0.0),
        Gap            => Opt_Gap.Val (Gap (Px (10.0))));

   function Column_Style return Style_Rules is
     (Empty_Style with Delta
        Display        => Opt_Display.Val (Flex),
        Flex_Direction => Opt_Flex_Dir.Val (Adi.CSS_Styles.Column),
        Align_Items    => Opt_Align_Items.Val (Center),
        Gap            => Opt_Gap.Val (Gap (Px (6.0))));

   function Zone_Style return Style_Rules is
     (Column_Style with Delta
        Background_Color => Opt_Bg_Color.Val (Panel),
        Border_Width     => [others => Opt_Length.Val (Px (1.0))],
        Border_Color     => [others => Opt_Edge_Color.Val (Edge)],
        Border_Radius    => [others => Opt_Length.Val (Px (8.0))],
        Padding          => [others => Opt_Length.Val (Px (12.0))],
        Flex_Grow        => Opt_Flex_Grow.Val (1.0),
        Flex_Basis       => Opt_Flex_Basis.Val (Basis (Px (0.0))));
   --  A region fills half the body width, and the whole height it leaves

   function Root_Style return Style_Rules is
     (Empty_Style with Delta
        Display          => Opt_Display.Val (Flex),
        Flex_Direction   => Opt_Flex_Dir.Val (Adi.CSS_Styles.Column),
        Background_Color => Opt_Bg_Color.Val (Canvas),
        Padding          => [others => Opt_Length.Val (Px (12.0))],
        Gap              => Opt_Gap.Val (Gap (Px (10.0))));

   function Band_Style return Style_Rules is
     (Row_Style with Delta
        Padding =>
          [Top    => Opt_Length.Val (Px (10.0)),
           Right  => Opt_Length.Val (Px (16.0)),
           Bottom => Opt_Length.Val (Px (10.0)),
           Left   => Opt_Length.Val (Px (16.0))]);

   function Sunken_Surface return Style_Rules is
     (Empty_Style with Delta
        Background_Color => Opt_Bg_Color.Val (Sunken),
        Border_Width     =>
          [Top    => Opt_Length.Val (Px (1.0)),
           Right  => Opt_Length.Val (Px (1.0)),
           Bottom => Opt_Length.Val (Px (1.0)),
           Left   => Opt_Length.Val (Px (1.0))],
        Border_Color     =>
          [Top    => Opt_Edge_Color.Val (Sunken_Top),
           Right  => Opt_Edge_Color.Val (Sunken_Top),
           Bottom => Opt_Edge_Color.Val (Sunken_Lit),
           Left   => Opt_Edge_Color.Val (Sunken_Top)],
        Border_Radius    => [others => Opt_Length.Val (Px (4.0))],
        Padding          => [others => Opt_Length.Val (Px (6.0))],
        Flex_Shrink      => Opt_Flex_Shrink.Val (0.0));
   --  The status bar: a darker panel under a darker top edge, a lit
   --  bottom one, the bevel of an inset field

   function No_Title return Style_Rules is
     (Empty_Style with Delta Color => Opt_Text_Color.Val (RGBA (0, 0, 0, 0.0)));
   --  The label a container or a switch carries is the name the bridge
   --  reports, not a caption: the window title is drawn by the window
   --  decoration and the region titles by their own label widget, so
   --  the label channel is declared, never displayed

   procedure Dress_Text
     (H : Widget_Handle; Tint : Color_Value; Centered : Boolean := False)
   is
      Rules : Style_Rules :=
        (Empty_Style with Delta Color => Opt_Text_Color.Val (Tint));
   begin
      if Centered then
         Rules.Text_Align := Opt_Text_Align.Val (Text_Center);
      end if;
      Set_Dress (H, Label_Part, Rules, Empty_Style, Empty_Style, Empty_Style);
   end Dress_Text;

   procedure Dress_Button (B : Button_Handle) is
      Base : constant Style_Rules :=
        (Empty_Style with Delta
           Display          => Opt_Display.Val (Inline_Flex),
           Background_Color => Opt_Bg_Color.Val (Panel),
           Color            => Opt_Text_Color.Val (Ink),
           Border_Width     => [others => Opt_Length.Val (Px (1.0))],
           Border_Color     => [others => Opt_Edge_Color.Val (Edge)],
           Border_Radius    => [others => Opt_Length.Val (Px (4.0))],
           Padding          =>
             [Top    => Opt_Length.Val (Px (6.0)),
              Right  => Opt_Length.Val (Px (14.0)),
              Bottom => Opt_Length.Val (Px (6.0)),
              Left   => Opt_Length.Val (Px (14.0))]);
   begin
      Set_Dress (Widget_Handle'(+B), Main_Part, Base, Empty_Style,
                 Empty_Style, Empty_Style);
      Dress_Text (Widget_Handle'(+B), Ink);
   end Dress_Button;

   procedure Dress_Slider (S : Sliders.Slider_Handle; Tint : Color_Value) is
      Boxed : constant Style_Rules :=
        (Empty_Style with Delta
           Width  => Opt_Size.Val (Size (Px (28.0))),
           Height => Opt_Size.Val (Size (Px (130.0))));
      Track : constant Style_Rules :=
        (Empty_Style with Delta
           Background_Color => Opt_Bg_Color.Val (Edge),
           Border_Radius    => [others => Opt_Length.Val (Px (3.0))],
           Width            => Opt_Size.Val (Size (Px (6.0))));
      Fill : constant Style_Rules :=
        (Empty_Style with Delta
           Background_Color => Opt_Bg_Color.Val (Tint),
           Border_Radius    => [others => Opt_Length.Val (Px (3.0))],
           Width            => Opt_Size.Val (Size (Px (6.0))));
      Thumb : constant Style_Rules :=
        (Empty_Style with Delta
           Background_Color => Opt_Bg_Color.Val (Field_Bg),
           Border_Width     => [others => Opt_Length.Val (Px (2.0))],
           Border_Color     => [others => Opt_Edge_Color.Val (Tint)],
           Border_Radius    => [others => Opt_Length.Val (Px (9.0))],
           Width            => Opt_Size.Val (Size (Px (18.0))),
           Height           => Opt_Size.Val (Size (Px (18.0))));
   begin
      Set_Dress (Sliders."+" (S), Main_Part, Boxed,
                 Empty_Style, Empty_Style, Empty_Style);
      Set_Dress (Sliders."+" (S), Scroll_Part, Track,
                 Empty_Style, Empty_Style, Empty_Style);
      Set_Dress (Sliders."+" (S), Indicator_Part, Fill,
                 Empty_Style, Empty_Style, Empty_Style);
      Set_Dress (Sliders."+" (S), Knob_Part, Thumb,
                 Empty_Style, Empty_Style, Empty_Style);
   end Dress_Slider;

   procedure Dress_Field (F : Inputs.Value_Input_Handle) is
      Field : constant Widget_Handle := Inputs."+" (F);
      Base : constant Style_Rules :=
        (Empty_Style with Delta
           Width            => Opt_Size.Val (Size (Px (56.0))),
           Background_Color => Opt_Bg_Color.Val (Field_Bg),
           Border_Width     => [others => Opt_Length.Val (Px (1.0))],
           Border_Color     => [others => Opt_Edge_Color.Val (Edge)],
           Border_Radius    => [others => Opt_Length.Val (Px (4.0))],
           Padding          =>
             [Top    => Opt_Length.Val (Px (6.0)),
              Right  => Opt_Length.Val (Px (10.0)),
              Bottom => Opt_Length.Val (Px (6.0)),
              Left   => Opt_Length.Val (Px (10.0))]);
      Focused : constant Style_Rules :=
        (Empty_Style with Delta
           Border_Color => [others => Opt_Edge_Color.Val (Ink_Dim)]);
      Text : constant Style_Rules :=
        (Empty_Style with Delta
           Color      => Opt_Text_Color.Val (Ink),
           Text_Align => Opt_Text_Align.Val (Text_Center));
      --  The cursor and the selection are panels whose colour is the
      --  part style and nothing else: an unstyled part paints nothing
      --  at all, so a field without these two shows neither a caret
      --  nor the text it selects
      Cursor : constant Style_Rules :=
        (Empty_Style with Delta Background_Color => Opt_Bg_Color.Val (Ink));
      Chosen : constant Style_Rules :=
        (Empty_Style with Delta
           Background_Color => Opt_Bg_Color.Val (RGBA (25, 90, 200, 0.22)));
   begin
      Set_Dress (Field, Main_Part, Base, Empty_Style, Empty_Style, Focused);
      Set_Dress (Field, Text_Part, Text, Empty_Style, Empty_Style, Empty_Style);
      Set_Dress (Field, Cursor_Part, Cursor,
                 Empty_Style, Empty_Style, Empty_Style);
      Set_Dress (Field, Selected_Part, Chosen,
                 Empty_Style, Empty_Style, Empty_Style);
   end Dress_Field;

   procedure Dress_Switch (H : Adi.Widget.Button.Switch.Switch_Handle) is
      Switch : constant Widget_Handle := Adi.Widget.Button.Switch."+" (H);
      Track : constant Style_Rules :=
        (Empty_Style with Delta
           Background_Color => Opt_Bg_Color.Val (Field_Bg),
           Border_Width     => [others => Opt_Length.Val (Px (1.0))],
           Border_Color     => [others => Opt_Edge_Color.Val (Edge)],
           Border_Radius    => [others => Opt_Length.Val (Px (11.0))],
           Width            => Opt_Size.Val (Size (Px (40.0))),
           Height           => Opt_Size.Val (Size (Px (22.0))));
      Knob : constant Style_Rules :=
        (Empty_Style with Delta
           Background_Color => Opt_Bg_Color.Val (Ink_Dim),
           Border_Radius    => [others => Opt_Length.Val (Px (8.0))],
           Margin           => [others => Set_Margin_Side (Px (2.0))],
           Width            => Opt_Size.Val (Size (Px (16.0))),
           Height           => Opt_Size.Val (Size (Px (16.0))));
   begin
      Set_Dress (Switch, Main_Part, Track,
                 Empty_Style, Empty_Style, Empty_Style);
      Set_Dress (Switch, Knob_Part, Knob,
                 Empty_Style, Empty_Style, Empty_Style);
      --  The switch's name is its label, the channel the bridge reads:
      --  the visible one is the Mute label before it in the row
      Set_Dress (Switch, Label_Part, No_Title,
                 Empty_Style, Empty_Style, Empty_Style);
   end Dress_Switch;

   --  Refresh ---------------------------------------------------------------

   procedure Refresh is
   begin
      if Refreshing then
         return;
      end if;
      Refreshing := True;

      for C in Channel_Kind loop
         Sliders.Set_Value (Views (C).Slider, Level_Of (C));
         Inputs.Set_Value (Views (C).Field, Level_Of (C));
         Set_Text (Views (C).Readout, Image (Level_Of (C)));
         Adi.Widget.Button.Switch.Set_Checked (Views (C).Mute, Muted_Of (C));
      end loop;

      Refreshing := False;

      if Live_Window /= Null_Window_Handle then
         Request_Redraw (Live_Window);
      end if;
   end Refresh;

   procedure Announce (C : Channel_Kind) is
   begin
      Set_Text (Status_Line, Channel_Name (C) & ": level " & Image (Level_Of (C)));
   end Announce;

   procedure Changed (C : Channel_Kind) is
   begin
      Refresh;
      Announce (C);
   end Changed;

   --  Callbacks -------------------------------------------------------------

   procedure On_Slider_Changed
     (W : Widget_Handle; Value : Level_Range)
   is
   begin
      --  Both channels are dressed by the same routine, so the widget
      --  the signal names is what tells which one moved
      for C in Channel_Kind loop
         if W = Sliders."+" (Views (C).Slider) then
            Set_Level (C, Value);
            Changed (C);
            return;
         end if;
      end loop;
   end On_Slider_Changed;

   procedure On_Field_Changed
     (W : Widget_Handle; Value : Level_Range)
   is
   begin
      for C in Channel_Kind loop
         if W = Inputs."+" (Views (C).Field) then
            Set_Level (C, Value);
            Changed (C);
            return;
         end if;
      end loop;
   end On_Field_Changed;

   procedure On_Mute (W : Widget_Handle) is
   begin
      --  The two channels carry the same control, so the widget the
      --  signal names is what tells which one was toggled
      for C in Channel_Kind loop
         if W = Adi.Widget.Button.Switch."+" (Views (C).Mute) then
            Set_Muted (C, Adi.Widget.Button.Switch.Is_Checked (Views (C).Mute));
            Refresh;
            Set_Text (Status_Line,
                      Channel_Name (C)
                      & (if Muted_Of (C) then " muted" else " unmuted"));
            return;
         end if;
      end loop;
   end On_Mute;

   procedure On_Apply (W : Widget_Handle) is
      pragma Unreferenced (W);
   begin
      if not Adi.Widget.Dialog.Is_Shown (Confirm) then
         Adi.Widget.Dialog.Show (Confirm);
      end if;
   end On_Apply;

   procedure On_Confirm_Result
     (W            : Widget_Handle;
      Button_Index : Natural;
      Button_Text  : String)
   is
      pragma Unreferenced (W, Button_Index);
   begin
      --  The primary button is the only path to the state file: a
      --  dismissal (index 0) and Cancel write nothing, and the display
      --  goes back to the model either way
      if Button_Text = "OK" then
         Mixer_Store.Save;
         Set_Text (Status_Line, "Levels applied");
      end if;
      Refresh;
   end On_Confirm_Result;

   procedure Keep_Presented (DT : Duration) is
      pragma Unreferenced (DT);
   begin
      Request_Redraw (Live_Window);
   end Keep_Presented;

begin
   Mixer_Store.Load;

   App.Init;
   Adi.Layout_Util.Set_Px_Maps_To_Dip (True);
   App.Set_Target_FPS (60);

   declare
      W : constant Window_Handle :=
        Create_Window_Handle
          ("Mixer", Adi.Window.Extent (Px (420.0), Px (480.0)));
   begin
      Root := Adi.Widget.Box.Create_Handle;
      --  A container's own label is what the bridge reads as the
      --  window title, and it stays invisible: a widget label is also
      --  painted, which would duplicate in the body the title the
      --  window decoration already shows
      Set_Label (Widget_Handle'(+Root), "Mixer");
      Set_Dress (Widget_Handle'(+Root), Main_Part, Root_Style,
                 Empty_Style, Empty_Style, Empty_Style);
      Set_Dress (Widget_Handle'(+Root), Label_Part, No_Title,
                 Empty_Style, Empty_Style, Empty_Style);

      --  The channel row: two regions side by side, each holding its
      --  title, its Volume slider over its readout, and its Level input
      Channels := Adi.Widget.Box.Create_Handle;
      Set_Dress (Widget_Handle'(+Channels), Main_Part,
                 (Row_Style with Delta
                    Align_Items => Opt_Align_Items.Val (Stretch),
                    Flex_Grow   => Opt_Flex_Grow.Val (1.0)),
                 Empty_Style, Empty_Style, Empty_Style);

      for C in Channel_Kind loop
         Views (C).Section := Adi.Widget.Box.Create_Handle;
         Set_Dress (Widget_Handle'(+Views (C).Section), Main_Part, Zone_Style,
                    Empty_Style, Empty_Style, Empty_Style);
         --  The box is the channel's region: its label is the name the
         --  scenarios look the region up by, and the bridge reports it
         --  apart from the text since Adi2's #22. The label channel is
         --  declared, never painted: the region title below is the
         --  visible one, and painting both would show the name twice
         Set_Label (Widget_Handle'(+Views (C).Section), Channel_Name (C));
         Set_Dress (Widget_Handle'(+Views (C).Section), Label_Part, No_Title,
                    Empty_Style, Empty_Style, Empty_Style);

         Views (C).Title := Adi.Widget.Label.Create_Handle (Channel_Name (C));
         Dress_Text (Widget_Handle'(+Views (C).Title), Channel_Tint (C),
                     Centered => True);

         --  The slider is named by the label before it in tree order,
         --  the bridge's counterpart of a mnemonic widget (G085)
         Views (C).Volume_Label := Adi.Widget.Label.Create_Handle ("Volume");
         Dress_Text (Widget_Handle'(+Views (C).Volume_Label), Ink,
                     Centered => True);

         Views (C).Slider :=
           Sliders.Create_Handle
             (Min => Level_Range'First, Max => Level_Range'Last,
              Value => Level_Of (C));
         Sliders.Set_Step (Views (C).Slider, 1);
         Sliders.Set_Orientation (Views (C).Slider, Sliders.Vertical);
         Dress_Slider (Views (C).Slider, Channel_Tint (C));
         Sliders.Connect_Changed
           (Views (C).Slider, On_Slider_Changed'Unrestricted_Access);

         --  The level shows beside the control, so the graduations need
         --  no label of their own
         Views (C).Readout :=
           Adi.Widget.Label.Create_Handle (Image (Level_Of (C)));
         Dress_Text (Widget_Handle'(+Views (C).Readout), Ink_Dim,
                     Centered => True);

         --  The value input is named the same way, by the "Level" label
         --  before it (G090)
         Views (C).Level_Label := Adi.Widget.Label.Create_Handle ("Level");
         Dress_Text (Widget_Handle'(+Views (C).Level_Label), Ink);

         Views (C).Field :=
           Inputs.Create_Handle
             (Min => Level_Range'First, Max => Level_Range'Last,
              Value => Level_Of (C));
         Inputs.Set_Step (Views (C).Field, 1);
         Dress_Field (Views (C).Field);
         Inputs.Connect_Value_Changed
           (Views (C).Field, On_Field_Changed'Unrestricted_Access);

         --  The mute toggle: the toolkit's switch, the two-state
         --  control the `toggle button` role resolves to, named by its
         --  label — the "Mute" label before it is the visible one
         Views (C).Mute_Label := Adi.Widget.Label.Create_Handle ("Mute");
         Dress_Text (Widget_Handle'(+Views (C).Mute_Label), Ink);
         Views (C).Mute :=
           Adi.Widget.Button.Switch.Create_Handle (Checked => Muted_Of (C));
         Set_Label (Adi.Widget.Button.Switch."+" (Views (C).Mute), "Mute");
         Dress_Switch (Views (C).Mute);
         Adi.Widget.Button.Switch.Connect_Clicked
           (Views (C).Mute, On_Mute'Unrestricted_Access);

         declare
            Volume_Row : constant Adi.Widget.Box.Box_Handle :=
              Adi.Widget.Box.Create_Handle;
            Level_Row  : constant Adi.Widget.Box.Box_Handle :=
              Adi.Widget.Box.Create_Handle;
            Mute_Row   : constant Adi.Widget.Box.Box_Handle :=
              Adi.Widget.Box.Create_Handle;
         begin
            Set_Dress (Widget_Handle'(+Volume_Row), Main_Part, Column_Style,
                       Empty_Style, Empty_Style, Empty_Style);
            Add_Child (Volume_Row, Widget_Handle'(+Views (C).Volume_Label));
            Add_Child (Volume_Row, Sliders."+" (Views (C).Slider));
            Add_Child (Volume_Row, Widget_Handle'(+Views (C).Readout));

            Set_Dress (Widget_Handle'(+Level_Row), Main_Part, Row_Style,
                       Empty_Style, Empty_Style, Empty_Style);
            Add_Child (Level_Row, Widget_Handle'(+Views (C).Level_Label));
            Add_Child (Level_Row, Inputs."+" (Views (C).Field));

            Set_Dress (Widget_Handle'(+Mute_Row), Main_Part, Row_Style,
                       Empty_Style, Empty_Style, Empty_Style);
            Add_Child (Mute_Row, Widget_Handle'(+Views (C).Mute_Label));
            Add_Child (Mute_Row,
                       Adi.Widget.Button.Switch."+" (Views (C).Mute));

            Add_Child (Views (C).Section, Widget_Handle'(+Views (C).Title));
            Add_Child (Views (C).Section, Widget_Handle'(+Volume_Row));
            Add_Child (Views (C).Section, Widget_Handle'(+Level_Row));
            Add_Child (Views (C).Section, Widget_Handle'(+Mute_Row));
         end;

         Add_Child (Channels, Widget_Handle'(+Views (C).Section));
      end loop;

      --  The Apply control: the only way to reach the state file
      Apply_Row := Adi.Widget.Box.Create_Handle;
      Set_Dress (Widget_Handle'(+Apply_Row), Main_Part, Band_Style,
                 Empty_Style, Empty_Style, Empty_Style);
      Apply_Btn := Adi.Widget.Button.Create_Handle ("Apply");
      Dress_Button (Apply_Btn);
      Connect_Clicked (Apply_Btn, On_Apply'Unrestricted_Access);
      Add_Child (Apply_Row, Widget_Handle'(+Apply_Btn));

      --  The status line: the last row of the window, spanning its width
      Status_Bar := Adi.Widget.Box.Create_Handle;
      Set_Dress (Widget_Handle'(+Status_Bar), Main_Part, Sunken_Surface,
                 Empty_Style, Empty_Style, Empty_Style);
      Status_Line := Adi.Widget.Label.Create_Handle ("");
      Set_Dress
        (Widget_Handle'(+Status_Line), Label_Part,
         (Empty_Style with Delta
            Color      => Opt_Text_Color.Val (Ink_Dim),
            Min_Height => Opt_Size.Val (Size (Px (16.0)))),
         Empty_Style, Empty_Style, Empty_Style);
      Add_Child (Status_Bar, Widget_Handle'(+Status_Line));

      Add_Child (Root, Widget_Handle'(+Channels));
      Add_Child (Root, Widget_Handle'(+Apply_Row));
      Add_Child (Root, Widget_Handle'(+Status_Bar));

      --  The confirmation: created and wired here, shown by Apply. Its
      --  styles are the package-level defaults, so the panel, the
      --  message and the buttons paint even though the dialog builds
      --  its content on Show
      declare
         Panel_Rules : constant Style_Rules :=
           (Surface (Field_Bg) with Delta
              Min_Width => Opt_Size.Val (Size (Px (240.0))),
              Max_Width => Opt_Size.Val (Size (Px (320.0))),
              Gap       => Opt_Gap.Val (Gap (Px (14.0))));
         Title_Rules : constant Style_Rules :=
           (Empty_Style with Delta Color => Opt_Text_Color.Val (Ink));
         Message_Rules : constant Style_Rules :=
           (Empty_Style with Delta Color => Opt_Text_Color.Val (Ink_Dim));
         Row_Rules : constant Style_Rules :=
           (Row_Style with Delta
              Justify_Content => Opt_Justify.Val (Flex_End));
         Button_Rules : constant Style_Rules :=
           (Empty_Style with Delta
              Background_Color => Opt_Bg_Color.Val (Panel),
              Color            => Opt_Text_Color.Val (Ink),
              Border_Width     => [others => Opt_Length.Val (Px (1.0))],
              Border_Color     => [others => Opt_Edge_Color.Val (Edge)],
              Border_Radius    => [others => Opt_Length.Val (Px (4.0))],
              Padding          => [others => Opt_Length.Val (Px (10.0))]);
         Primary_Rules : constant Style_Rules :=
           (Empty_Style with Delta
              Background_Color => Opt_Bg_Color.Val (Bass_Ink),
              Color            => Opt_Text_Color.Val (Field_Bg),
              Border_Radius    => [others => Opt_Length.Val (Px (4.0))],
              Padding          => [others => Opt_Length.Val (Px (10.0))]);
      begin
         Adi.Widget.Dialog.Set_Default_Panel_Style
           ([Main_Part => (Style => Styled (Panel_Rules), Enabled => True), others => <>]);
         Adi.Widget.Dialog.Set_Default_Title_Style
           ([Label_Part => (Style => Styled (Title_Rules), Enabled => True), others => <>]);
         Adi.Widget.Dialog.Set_Default_Message_Style
           ([Label_Part => (Style => Styled (Message_Rules), Enabled => True), others => <>]);
         Adi.Widget.Dialog.Set_Default_Button_Row_Style
           ([Main_Part => (Style => Styled (Row_Rules), Enabled => True), others => <>]);
         Adi.Widget.Dialog.Set_Default_Button_Style
           ([Main_Part  => (Style => Styled (Button_Rules), Enabled => True),
             Label_Part => (Style => Styled (Button_Rules), Enabled => True),
             others     => <>]);
         Adi.Widget.Dialog.Set_Default_Primary_Button_Style
           ([Main_Part  => (Style => Styled (Primary_Rules), Enabled => True),
             Label_Part => (Style => Styled (Primary_Rules), Enabled => True),
             others     => <>]);
      end;

      Confirm := Adi.Widget.Dialog.Create_Handle;
      Adi.Widget.Dialog.Attach_Window (Confirm, W);
      Set_Dress (Adi.Widget.Dialog."+" (Confirm), Main_Part,
                 (Empty_Style with Delta Background_Color =>
                    Opt_Bg_Color.Val (RGBA (0, 0, 0, 0.45))),
                 Empty_Style, Empty_Style, Empty_Style);
      Adi.Widget.Dialog.Set_Title (Confirm, "Confirm");
      Adi.Widget.Dialog.Set_Message (Confirm, "Apply the levels to the mixer?");
      Adi.Widget.Dialog.Set_OK_Cancel (Confirm);
      Adi.Widget.Dialog.Connect_Result
        (Confirm, On_Confirm_Result'Unrestricted_Access);

      Set_Root (W, Widget_Handle'(+Root));
      Adi.MCP.Initialize (W);

      Live_Window := W;
      Refresh;
      --  A frame presents when it draws: ask for one every frame, so a
      --  change made through the bridge shows without a mouse motion
      Adi.Window.Connect_Tick (W, Keep_Presented'Unrestricted_Access);

      App.Add_Window (W);
      --  The first channel's slider holds the keyboard on a fresh app:
      --  an arrow key on the focused slider moves its level by one step
      Adi.Window.Set_Focus (W, Sliders."+" (Views (Bass).Slider));
      App.Run;
      Adi.MCP.Finalize;
   end;
end Mixer;
