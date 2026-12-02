-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-- -----------------------------------------------------------------------------

--  ToDoMVC, the Adi2 projection (cf. ../ToDoMVC.md): the third witness
--  of the GUI suite, driven over Adi2's own development bridge
--  (Adi.MCP, file IPC) instead of the accessibility bus, cf.
--  ../../../backends/adi2.
--
--  Widget naming, per the conventions the bridge allows (it serializes
--  one text field per widget, no accessible-name channel): a text
--  widget is named by its text — a button is what it displays — and a
--  widget carrying none is named by the label that immediately
--  precedes it in tree order, which is how the two fields and the two
--  lists are named. The window title is the root widget's own label.
--
--  Layout, per the specification: the header on top (creation line and
--  the Show Done List control), the two zones side by side in the body
--  — each with its own list and, under it, the controls that apply to
--  it — and the status bar as the last row of the window. The body
--  grows to fill the window height, so the status bar stays glued to
--  the bottom edge whatever the number of todos.
--
--  The Done zone display is Adi2's switch, the toolkit's two-state
--  control: it is the widget the adi2 backend resolves the `checkbox`
--  role to, and its toggled state is the one it reports as `checked`.
--
--  Probe activation: the bridge is a development-profile build of
--  Adi2. This application calls Adi.MCP.Initialize, a no-op in
--  validation and release builds, which compile the documented stub.
-- -----------------------------------------------------------------------------

pragma Ada_2022;

with Ada.Strings.Unbounded;

with Adi.App;
with Adi.CSS_Styles;         use Adi.CSS_Styles;
with Adi.Layout_Util;
with Adi.MCP;
with Adi.Widget;             use Adi.Widget;
with Adi.Widget.Box;         use Adi.Widget.Box;
with Adi.Widget.Button;      use Adi.Widget.Button;
with Adi.Widget.Button.Switch;
with Adi.Widget.Label;       use Adi.Widget.Label;
with Adi.Widget.List_Box;
with Adi.Widget.Text_Input;
with Adi.Widget_Styles;      use Adi.Widget_Styles;
with Adi.Window;             use Adi.Window;

with TodoMVC_Model;
with TodoMVC_Store;

procedure TodoMVC is

   package Label_List is new Adi.Widget.List_Box
     (Adi.Widget.Label.Label_Widget);

   use TodoMVC_Model;

   Max_Todos : constant := 256;

   type Index_Array is array (1 .. Max_Todos) of Natural;

   --  Palette: a sober light theme. The two todo states are told apart
   --  by colour (blue to do, green done), and the status bar is drawn
   --  sunken — a darker panel under a darker top edge — so that it
   --  reads as the bottom band of the window even when its counter has
   --  nothing to announce.

   Canvas     : constant Color_Value := RGB (250, 250, 250);
   Panel      : constant Color_Value := RGB (238, 240, 243);
   Field_Bg   : constant Color_Value := RGB (255, 255, 255);
   Ink        : constant Color_Value := RGB (33, 37, 41);
   Ink_Dim    : constant Color_Value := RGB (108, 117, 125);
   Edge       : constant Color_Value := RGB (206, 212, 218);
   Todo_Ink   : constant Color_Value := RGB (25, 90, 200);
   Done_Ink   : constant Color_Value := RGB (32, 122, 60);
   Sunken     : constant Color_Value := RGB (228, 231, 235);
   Sunken_Top : constant Color_Value := RGB (176, 183, 191);
   Sunken_Lit : constant Color_Value := RGB (255, 255, 255);

   App         : Adi.App.App;
   Live_Window : Window_Handle := Null_Window_Handle;

   Root          : Adi.Widget.Box.Box_Handle;

   Header_Row    : Adi.Widget.Box.Box_Handle;
   New_Label     : Label_Handle;
   New_Task      : Adi.Widget.Text_Input.Text_Input_Handle;
   Create_Btn    : Button_Handle;
   Show_Label    : Label_Handle;
   Show_Switch   : Adi.Widget.Button.Switch.Switch_Handle;
   --  The Done zone display, a two-state control: the label names it,
   --  per the bridge's naming convention, and it is named as well

   Edit_Row      : Adi.Widget.Box.Box_Handle;
   Edit_Label    : Label_Handle;
   Edit_Task     : Adi.Widget.Text_Input.Text_Input_Handle;

   Zones         : Adi.Widget.Box.Box_Handle;
   To_Do_Section : Adi.Widget.Box.Box_Handle;
   To_Do_Title   : Label_Handle;
   To_Do_List    : Label_List.List_Box_Handle;
   Actions_Row   : Adi.Widget.Box.Box_Handle;
   Complete_Btn  : Button_Handle;
   Edit_Btn      : Button_Handle;
   Delete_Btn    : Button_Handle;

   Done_Section  : Adi.Widget.Box.Box_Handle;
   Done_Title    : Label_Handle;
   Done_List     : Label_List.List_Box_Handle;
   Forget_Row    : Adi.Widget.Box.Box_Handle;
   Forget_Btn    : Button_Handle;

   Status_Bar    : Adi.Widget.Box.Box_Handle;
   Counter       : Label_Handle;

   Todos    : Todo_List;
   Selected : Natural := 0;
   --  The selected todo, by position in the model (0 = no selection)
   Editing  : Natural := 0;
   --  The todo whose edition is open (0 = no edition)

   To_Do_Rows : Index_Array := [others => 0];
   Done_Rows  : Index_Array := [others => 0];
   To_Do_Last : Natural := 0;
   Done_Last  : Natural := 0;
   --  The model index of each list row, for the selection mapping

   Refreshing : Boolean := False;

   --  Styles ---------------------------------------------------------------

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

   function List_Surface (Tint : Color_Value) return Style_Rules is
     (Surface (Field_Bg) with Delta
        Border_Color => [others => Opt_Edge_Color.Val (Tint)],
        Min_Height   => Opt_Size.Val (Size (Px (90.0))),
        Flex_Grow    => Opt_Flex_Grow.Val (1.0));
   --  A list is a display zone: it grows to fill the height its zone
   --  leaves, and keeps a minimal one, so that two empty lists still
   --  read as display zones on a fresh app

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
   --  The root's label is the only channel the bridge gives the window
   --  title: it is declared, never displayed, since the window
   --  decoration already carries it. The switch's label is declared
   --  the same way, the visible name being a label widget of its own.

   function Row_Style return Style_Rules is
     (Empty_Style with Delta
        Display        => Opt_Display.Val (Flex),
        Flex_Direction => Opt_Flex_Dir.Val (Adi.CSS_Styles.Row),
        Align_Items    => Opt_Align_Items.Val (Center),
        Flex_Shrink    => Opt_Flex_Shrink.Val (0.0),
        Gap            => Opt_Gap.Val (Gap (Px (10.0))));

   function Root_Style return Style_Rules is
     (Empty_Style with Delta
        Display          => Opt_Display.Val (Flex),
        Flex_Direction   => Opt_Flex_Dir.Val (Adi.CSS_Styles.Column),
        Background_Color => Opt_Bg_Color.Val (Canvas),
        Gap              => Opt_Gap.Val (Gap (Px (10.0))));
   --  No padding on the root itself: the bands carry their own, and
   --  the status bar spans the window width because nothing insets it

   function Band_Style return Style_Rules is
     (Row_Style with Delta
        Padding =>
          [Top    => Opt_Length.Val (Px (10.0)),
           Right  => Opt_Length.Val (Px (16.0)),
           Bottom => Opt_Length.Val (Px (10.0)),
           Left   => Opt_Length.Val (Px (16.0))]);

   function Column_Style return Style_Rules is
     (Empty_Style with Delta
        Display        => Opt_Display.Val (Flex),
        Flex_Direction => Opt_Flex_Dir.Val (Adi.CSS_Styles.Column),
        Gap            => Opt_Gap.Val (Gap (Px (8.0))));

   function Zone_Style return Style_Rules is
     (Column_Style with Delta
        Background_Color => Opt_Bg_Color.Val (Panel),
        Border_Width     => [others => Opt_Length.Val (Px (1.0))],
        Border_Color     => [others => Opt_Edge_Color.Val (Edge)],
        Border_Radius    => [others => Opt_Length.Val (Px (8.0))],
        Padding          => [others => Opt_Length.Val (Px (10.0))],
        Flex_Grow        => Opt_Flex_Grow.Val (1.0),
        Flex_Basis       => Opt_Flex_Basis.Val (Basis (Px (0.0))));
   --  A zone fills half the body width, and the whole height it leaves

   procedure Dress_Text (H : Widget_Handle; Tint : Color_Value) is
      Rules : constant Style_Rules :=
        (Empty_Style with Delta Color => Opt_Text_Color.Val (Tint));
   begin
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

   procedure Dress_Switch (H : Adi.Widget.Button.Switch.Switch_Handle) is
      Track : constant Style_Rules :=
        (Empty_Style with Delta
           Background_Color => Opt_Bg_Color.Val (Edge),
           Border_Radius    => [others => Opt_Length.Val (Px (12.0))],
           Width            => Opt_Size.Val (Size (Px (44.0))),
           Height           => Opt_Size.Val (Size (Px (24.0))),
           Padding          => [others => Opt_Length.Val (Px (3.0))]);
      Knob : constant Style_Rules :=
        (Empty_Style with Delta
           Background_Color => Opt_Bg_Color.Val (Field_Bg),
           Border_Radius    => [others => Opt_Length.Val (Px (9.0))],
           Width            => Opt_Size.Val (Size (Px (18.0))),
           Height           => Opt_Size.Val (Size (Px (18.0))));
      Drawn : constant Style_Rules :=
        (Empty_Style with Delta
           Background_Color => Opt_Bg_Color.Val (Todo_Ink));
   begin
      Set_Dress (Adi.Widget.Button.Switch."+" (H), Main_Part,
                 Track, Empty_Style, Drawn, Empty_Style);
      Set_Dress (Adi.Widget.Button.Switch."+" (H), Knob_Part,
                 Knob, Empty_Style, Empty_Style, Empty_Style);
      --  The switch carries its own label, the name the bridge reads:
      --  the visible one is the label widget before it in the row
      Set_Dress (Adi.Widget.Button.Switch."+" (H), Label_Part,
                 No_Title, Empty_Style, Empty_Style, Empty_Style);
   end Dress_Switch;

   procedure Dress_Field (F : Adi.Widget.Text_Input.Text_Input_Handle) is
      Field : constant Widget_Handle := Adi.Widget.Text_Input."+" (F);
      Base : constant Style_Rules :=
        (Empty_Style with Delta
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
           Border_Color => [others => Opt_Edge_Color.Val (Todo_Ink)]);
      Text : constant Style_Rules :=
        (Empty_Style with Delta Color => Opt_Text_Color.Val (Ink));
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

   --  Refresh --------------------------------------------------------------

   procedure Refresh;
   procedure Commit_Edition;
   --  The lists, the zone display, the selection controls and the
   --  status bar, from the model

   function Row_Label
     (Title : String; Done_State : Boolean) return Label_Handle
   is
      H : constant Label_Handle := Adi.Widget.Label.Create_Handle (Title);
   begin
      Dress_Text (Widget_Handle'(+H),
                  (if Done_State then Done_Ink else Todo_Ink));
      return H;
   end Row_Label;

   procedure Refresh is
      Disabled : constant Boolean :=
        Selected = 0 or else Selected > Length (Todos);
      Any_Done : Boolean := False;
   begin
      if Refreshing then
         return;
      end if;
      Refreshing := True;

      Label_List.Clear_Rows (To_Do_List);
      Label_List.Clear_Rows (Done_List);
      To_Do_Last := 0;
      Done_Last  := 0;

      --  No todo is filtered out: a todo sits in the list of its own
      --  state, and the Show control chooses whether the Done zone is
      --  displayed at all.
      for I in 1 .. Length (Todos) loop
         declare
            Item : constant Todo := Todo_At (Todos, I);
            Row  : constant Label_Handle :=
              Row_Label (Ada.Strings.Unbounded.To_String (Item.Title),
                         Item.Done);
         begin
            if Item.Done then
               Any_Done := True;
               if Done_Last < Max_Todos then
                  Done_Last := Done_Last + 1;
                  Done_Rows (Done_Last) := I;
                  Label_List.Append_Row (Done_List, Widget_Handle'(+Row));
               end if;
            else
               if To_Do_Last < Max_Todos then
                  To_Do_Last := To_Do_Last + 1;
                  To_Do_Rows (To_Do_Last) := I;
                  Label_List.Append_Row (To_Do_List, Widget_Handle'(+Row));
               end if;
            end if;
         end;
      end loop;

      --  The Done zone goes away as a whole — title, list, frame and
      --  the Forget control — when the Show control is unchecked; the
      --  To do zone then takes the whole width.
      Set_Visible (Widget_Handle'(+Done_Section), Show_Done_List (Todos));

      --  The selection highlight follows the model selection, and the
      --  list that does not hold it carries none
      Label_List.Clear_Selection (To_Do_List);
      Label_List.Clear_Selection (Done_List);
      for R in 1 .. To_Do_Last loop
         if To_Do_Rows (R) = Selected then
            Label_List.Select_Row (To_Do_List, R);
         end if;
      end loop;
      for R in 1 .. Done_Last loop
         if Done_Rows (R) = Selected then
            Label_List.Select_Row (Done_List, R);
         end if;
      end loop;

      Set_Disabled (Widget_Handle'(+Complete_Btn), Disabled);
      Set_Disabled (Widget_Handle'(+Edit_Btn), Disabled);
      Set_Disabled (Widget_Handle'(+Delete_Btn), Disabled);
      --  Nothing to forget with no completed todo: the control stays
      --  in place, insensitive (the interface does not move)
      Set_Disabled (Widget_Handle'(+Forget_Btn), not Any_Done);

      Adi.Widget.Label.Set_Text (Counter, Counter_Text (Todos));
      Adi.Widget.Button.Switch.Set_Checked
        (Show_Switch, Show_Done_List (Todos));

      Refreshing := False;

      if Live_Window /= Null_Window_Handle then
         Request_Redraw (Live_Window);
      end if;
   end Refresh;

   procedure Changed is
   begin
      TodoMVC_Store.Save (Todos);
      Refresh;
   end Changed;

   --  Edition --------------------------------------------------------------

   procedure Commit_Edition is
      Edited : constant Natural := Editing;
      Text   : constant String :=
        Adi.Widget.Text_Input.Get_Text (Edit_Task);
   begin
      if Edited = 0 then
         return;
      end if;
      Editing := 0;
      Set_Visible (Widget_Handle'(+Edit_Row), False);
      --  An empty title destroys the todo, another todo's title is
      --  refused and the previous one stays; either way the selection
      --  may now point outside the model
      if not Rename (Todos, Edited, Text) then
         null;
      end if;
      if Selected > Length (Todos)
        or else (Selected /= 0 and then Todo_At (Todos, Selected).Done)
      then
         Selected := 0;
      end if;
      Changed;
   end Commit_Edition;

   procedure Commit_If_Editing is
   begin
      if Editing /= 0 then
         Commit_Edition;
      end if;
   end Commit_If_Editing;

   procedure Start_Edition is
      Item : constant Todo := Todo_At (Todos, Selected);
   begin
      Editing := Selected;
      Adi.Widget.Text_Input.Set_Text
        (Edit_Task, Ada.Strings.Unbounded.To_String (Item.Title));
      Set_Visible (Widget_Handle'(+Edit_Row), True);
      Set_Focused (Adi.Widget.Text_Input."+" (Edit_Task));
      Request_Redraw (Live_Window);
   end Start_Edition;

   procedure Selection_Changed (To_Do : Boolean);
   --  The list selection moved: To_Do = True for the `To do` list

   procedure Selection_Changed (To_Do : Boolean) is
      List   : constant Label_List.List_Box_Handle :=
        (if To_Do then To_Do_List else Done_List);
      Last   : constant Natural := (if To_Do then To_Do_Last else Done_Last);
      Chosen : Natural := 0;
   begin
      if Refreshing then
         return;
      end if;
      for R in 1 .. Last loop
         if Label_List.Is_Row_Selected (List, R) then
            Chosen := (if To_Do then To_Do_Rows (R) else Done_Rows (R));
         end if;
      end loop;
      if Chosen = 0 or else Chosen = Selected then
         return;
      end if;
      --  Leaving a todo commits the open edition (a real user's blur)
      Commit_If_Editing;
      Selected := Chosen;
      Refresh;
   end Selection_Changed;

   procedure On_To_Do_Selection (W : Widget_Handle) is
      pragma Unreferenced (W);
   begin
      Selection_Changed (True);
   end On_To_Do_Selection;

   procedure On_Done_Selection (W : Widget_Handle) is
      pragma Unreferenced (W);
   begin
      Selection_Changed (False);
   end On_Done_Selection;

   --  Callbacks ------------------------------------------------------------

   procedure Create_Typed is
      --  The creation line's one action: what its field holds is added,
      --  then the field is cleared. The button and the Return key both
      --  reach it, and neither can tell the other's press apart
   begin
      if Add (Todos, Adi.Widget.Text_Input.Get_Text (New_Task)) then
         Adi.Widget.Text_Input.Set_Text (New_Task, "");
      end if;
      Changed;
   end Create_Typed;

   procedure On_Create (W : Widget_Handle) is
      pragma Unreferenced (W);
   begin
      Create_Typed;
   end On_Create;

   procedure On_New_Task_Activated (W : Widget_Handle) is
      pragma Unreferenced (W);
   begin
      Create_Typed;
   end On_New_Task_Activated;

   procedure On_Edit_Activated (W : Widget_Handle) is
      pragma Unreferenced (W);
   begin
      Commit_Edition;
   end On_Edit_Activated;

   procedure On_Complete (W : Widget_Handle) is
      pragma Unreferenced (W);
   begin
      Commit_If_Editing;
      if Selected /= 0 and then Selected <= Length (Todos) then
         Toggle (Todos, Selected);
         --  A todo that moves into a collapsed Done zone leaves the
         --  eye, and with it the controls that apply to it
         if not Show_Done_List (Todos) and then Todo_At (Todos, Selected).Done
         then
            Selected := 0;
         end if;
         Changed;
      end if;
   end On_Complete;

   procedure On_Edit (W : Widget_Handle) is
      pragma Unreferenced (W);
   begin
      if Editing /= 0 then
         --  Pressing Edit again cancels the edition, title untouched
         Editing := 0;
         Set_Visible (Widget_Handle'(+Edit_Row), False);
         Request_Redraw (Live_Window);
      elsif Selected /= 0 and then Selected <= Length (Todos) then
         Start_Edition;
      end if;
   end On_Edit;

   procedure On_Delete (W : Widget_Handle) is
      pragma Unreferenced (W);
   begin
      Commit_If_Editing;
      if Selected /= 0 and then Selected <= Length (Todos) then
         Selected := Delete_And_Succeed (Todos, Selected);
         Changed;
      end if;
   end On_Delete;

   procedure On_Forget (W : Widget_Handle) is
      pragma Unreferenced (W);
   begin
      Commit_If_Editing;
      Clear_Completed (Todos);
      if Selected /= 0
        and then (Selected > Length (Todos)
                  or else Todo_At (Todos, Selected).Done)
      then
         Selected := 0;
      end if;
      Changed;
   end On_Forget;

   procedure On_Show (W : Widget_Handle) is
      pragma Unreferenced (W);
      Shown : constant Boolean :=
        Adi.Widget.Button.Switch.Is_Checked (Show_Switch);
   begin
      if Refreshing or else Shown = Show_Done_List (Todos) then
         return;
      end if;
      Commit_If_Editing;
      --  Unchecking clears a selection held by the Done zone before
      --  collapsing it: the controls never apply to an invisible todo
      if not Shown
        and then Selected /= 0
        and then Selected <= Length (Todos)
        and then Todo_At (Todos, Selected).Done
      then
         Selected := 0;
      end if;
      Set_Show_Done_List (Todos, Shown);
      Changed;
   end On_Show;

   procedure Keep_Presented (DT : Duration) is
      pragma Unreferenced (DT);
   begin
      Request_Redraw (Live_Window);
   end Keep_Presented;

begin
   TodoMVC_Store.Load (Todos);

   App.Init;
   Adi.Layout_Util.Set_Px_Maps_To_Dip (True);
   App.Set_Target_FPS (60);

   declare
      W : constant Window_Handle :=
        Create_Window_Handle
          ("ToDoMVC", Adi.Window.Extent (Px (760.0), Px (560.0)));
   begin
      Root := Adi.Widget.Box.Create_Handle;
      --  The bridge serializes no window title: the root widget's own
      --  label is the one name-carrying channel it exposes (a box's
      --  text falls back to its declared label), so the title goes
      --  there, and stays invisible: a widget label is also painted,
      --  at the widget's own corner, which would duplicate in the body
      --  the title the window decoration already shows
      Set_Label (Widget_Handle'(+Root), "ToDoMVC");
      Set_Dress (Widget_Handle'(+Root), Main_Part, Root_Style,
                 Empty_Style, Empty_Style, Empty_Style);
      Set_Dress (Widget_Handle'(+Root), Label_Part, No_Title,
                 Empty_Style, Empty_Style, Empty_Style);

      --  Header: the creation line — a label, the field it names, then
      --  Create — and the Show Done List control
      Header_Row := Adi.Widget.Box.Create_Handle;
      Set_Dress (Widget_Handle'(+Header_Row), Main_Part, Band_Style,
                 Empty_Style, Empty_Style, Empty_Style);
      New_Label := Adi.Widget.Label.Create_Handle ("New task");
      Dress_Text (Widget_Handle'(+New_Label), Ink);
      New_Task := Adi.Widget.Text_Input.Create_Handle;
      Dress_Field (New_Task);
      Create_Btn := Adi.Widget.Button.Create_Handle ("Create");
      Dress_Button (Create_Btn);
      Show_Label := Adi.Widget.Label.Create_Handle ("Show Done List");
      Dress_Text (Widget_Handle'(+Show_Label), Ink);
      Show_Switch := Adi.Widget.Button.Switch.Create_Handle (Checked => True);
      --  A switch derives from Label, and a label is named by its text,
      --  not by the widget label a box carries: the name goes there
      Adi.Widget.Label.Set_Text
        (Adi.Widget.Label.Try_As_Label
           (Adi.Widget.Button.Switch."+" (Show_Switch)),
         "Show Done List");
      Dress_Switch (Show_Switch);
      Add_Child (Header_Row, Widget_Handle'(+New_Label));
      Add_Child (Header_Row, Adi.Widget.Text_Input."+" (New_Task));
      Add_Child (Header_Row, Widget_Handle'(+Create_Btn));
      Add_Child (Header_Row, Widget_Handle'(+Show_Label));
      Add_Child (Header_Row, Adi.Widget.Button.Switch."+" (Show_Switch));
      Connect_Clicked (Create_Btn, On_Create'Unrestricted_Access);
      Adi.Widget.Button.Switch.Connect_Clicked
        (Show_Switch, On_Show'Unrestricted_Access);
      Adi.Widget.Text_Input.Connect_Activated
        (New_Task, On_New_Task_Activated'Unrestricted_Access);

      --  Edition line: built once, shown while an edition is open
      Edit_Row := Adi.Widget.Box.Create_Handle;
      Set_Dress (Widget_Handle'(+Edit_Row), Main_Part, Band_Style,
                 Empty_Style, Empty_Style, Empty_Style);
      Edit_Label := Adi.Widget.Label.Create_Handle ("Edit todo");
      Dress_Text (Widget_Handle'(+Edit_Label), Ink);
      Edit_Task := Adi.Widget.Text_Input.Create_Handle;
      Dress_Field (Edit_Task);
      Add_Child (Edit_Row, Widget_Handle'(+Edit_Label));
      Add_Child (Edit_Row, Adi.Widget.Text_Input."+" (Edit_Task));
      Adi.Widget.Text_Input.Connect_Activated
        (Edit_Task, On_Edit_Activated'Unrestricted_Access);
      Set_Visible (Widget_Handle'(+Edit_Row), False);

      --  The two zones, side by side: each holds its list and, under
      --  it, the controls that apply to its todos
      Zones := Adi.Widget.Box.Create_Handle;
      Set_Dress (Widget_Handle'(+Zones), Main_Part,
                 (Row_Style with Delta
                    Align_Items => Opt_Align_Items.Val (Stretch),
                    Padding     =>
                      [Top    => Opt_Length.Val (Px (0.0)),
                       Right  => Opt_Length.Val (Px (16.0)),
                       Bottom => Opt_Length.Val (Px (0.0)),
                       Left   => Opt_Length.Val (Px (16.0))],
                    Flex_Grow   => Opt_Flex_Grow.Val (1.0)),
                 Empty_Style, Empty_Style, Empty_Style);

      To_Do_Section := Adi.Widget.Box.Create_Handle;
      Set_Dress (Widget_Handle'(+To_Do_Section), Main_Part, Zone_Style,
                 Empty_Style, Empty_Style, Empty_Style);
      To_Do_Title := Adi.Widget.Label.Create_Handle ("To do");
      Dress_Text (Widget_Handle'(+To_Do_Title), Todo_Ink);
      To_Do_List := Label_List.Create_Handle;
      Label_List.Set_Selection_Mode (To_Do_List, Label_List.Single_Selection);
      Set_Dress
        (Label_List."+" (To_Do_List), Main_Part, List_Surface (Todo_Ink),
         Empty_Style, Empty_Style, Empty_Style);
      Label_List.Connect_Selection_Changed
        (To_Do_List, On_To_Do_Selection'Unrestricted_Access);
      Actions_Row := Adi.Widget.Box.Create_Handle;
      Set_Dress (Widget_Handle'(+Actions_Row), Main_Part, Row_Style,
                 Empty_Style, Empty_Style, Empty_Style);
      Complete_Btn := Adi.Widget.Button.Create_Handle ("Complete");
      Edit_Btn     := Adi.Widget.Button.Create_Handle ("Edit");
      Delete_Btn   := Adi.Widget.Button.Create_Handle ("Delete");
      Dress_Button (Complete_Btn);
      Dress_Button (Edit_Btn);
      Dress_Button (Delete_Btn);
      Add_Child (Actions_Row, Widget_Handle'(+Complete_Btn));
      Add_Child (Actions_Row, Widget_Handle'(+Edit_Btn));
      Add_Child (Actions_Row, Widget_Handle'(+Delete_Btn));
      Connect_Clicked (Complete_Btn, On_Complete'Unrestricted_Access);
      Connect_Clicked (Edit_Btn, On_Edit'Unrestricted_Access);
      Connect_Clicked (Delete_Btn, On_Delete'Unrestricted_Access);
      Add_Child (To_Do_Section, Widget_Handle'(+To_Do_Title));
      Add_Child (To_Do_Section, Label_List."+" (To_Do_List));
      Add_Child (To_Do_Section, Widget_Handle'(+Actions_Row));

      Done_Section := Adi.Widget.Box.Create_Handle;
      Set_Dress (Widget_Handle'(+Done_Section), Main_Part, Zone_Style,
                 Empty_Style, Empty_Style, Empty_Style);
      Done_Title := Adi.Widget.Label.Create_Handle ("Done");
      Dress_Text (Widget_Handle'(+Done_Title), Done_Ink);
      Done_List := Label_List.Create_Handle;
      Label_List.Set_Selection_Mode (Done_List, Label_List.Single_Selection);
      Set_Dress
        (Label_List."+" (Done_List), Main_Part, List_Surface (Done_Ink),
         Empty_Style, Empty_Style, Empty_Style);
      Label_List.Connect_Selection_Changed
        (Done_List, On_Done_Selection'Unrestricted_Access);
      Forget_Row := Adi.Widget.Box.Create_Handle;
      Set_Dress (Widget_Handle'(+Forget_Row), Main_Part, Row_Style,
                 Empty_Style, Empty_Style, Empty_Style);
      Forget_Btn := Adi.Widget.Button.Create_Handle ("Forget");
      Dress_Button (Forget_Btn);
      Add_Child (Forget_Row, Widget_Handle'(+Forget_Btn));
      Connect_Clicked (Forget_Btn, On_Forget'Unrestricted_Access);
      Add_Child (Done_Section, Widget_Handle'(+Done_Title));
      Add_Child (Done_Section, Label_List."+" (Done_List));
      Add_Child (Done_Section, Widget_Handle'(+Forget_Row));

      Add_Child (Zones, Widget_Handle'(+To_Do_Section));
      Add_Child (Zones, Widget_Handle'(+Done_Section));

      --  The status bar: the last row of the window, spanning its
      --  width, the counter's home
      Status_Bar := Adi.Widget.Box.Create_Handle;
      Set_Dress (Widget_Handle'(+Status_Bar), Main_Part, Sunken_Surface,
                 Empty_Style, Empty_Style, Empty_Style);
      Counter := Adi.Widget.Label.Create_Handle ("0 items left");
      Dress_Text (Widget_Handle'(+Counter), Ink_Dim);
      Add_Child (Status_Bar, Widget_Handle'(+Counter));

      Add_Child (Root, Widget_Handle'(+Header_Row));
      Add_Child (Root, Widget_Handle'(+Edit_Row));
      Add_Child (Root, Widget_Handle'(+Zones));
      Add_Child (Root, Widget_Handle'(+Status_Bar));

      Set_Root (W, Widget_Handle'(+Root));
      Adi.MCP.Initialize (W);

      Live_Window := W;
      Refresh;
      --  A frame presents when it draws: ask for one every frame, so a
      --  change made through the bridge shows without a mouse motion
      Adi.Window.Connect_Tick (W, Keep_Presented'Unrestricted_Access);

      App.Add_Window (W);
      --  The creation line holds the keyboard on a fresh app (spec):
      --  the window-level focus, not the widget's own state only
      Adi.Window.Set_Focus (W, Adi.Widget.Text_Input."+" (New_Task));
      App.Run;
      Adi.MCP.Finalize;
   end;
end TodoMVC;
