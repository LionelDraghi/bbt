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
--    button "Apply"          the change is applied through it
--    dialog "Confirm"        created by the press, with its own
--                           "OK" and "Cancel" buttons
--
--  Implemented so far: the window, the Apply control and the Confirm
--  dialog (increment 1), and the Volume slider of the Bass channel
--  (increment 2, G085): a GtkScale over the channel level, its
--  accessible name "Volume", its current value the one the backend's
--  Value interface sets and reads. The model (two channels, a level 0
--  to 10, a mute flag, an exclusive solo option) exists and is
--  persisted on confirmation, but its remaining widgets — the
--  spinbutton, the mute toggle, the solo group and the status line —
--  arrive with the vocabulary that can address them (G090, G045,
--  G040, cf. the spec). Until then the Treble channel is a plain
--  label, visual only, and its level is the default.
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
use type Glib.Gdouble;

with Gtk.Adjustment;
with Gtk.Box;
with Gtk.Button;
with Gtk.Dialog;
with Gtk.Enums;
with Gtk.Label;
with Gtk.Main;
with Gtk.Scale;
with Gtk.Widget;
with Gtk.Window;

procedure Mixer is

   --  Model ------------------------------------------------------------------

   type Channel_Kind is (Bass, Treble);

   type Level_Range is range 0 .. 10;

   type Solo_Option is (None, Bass, Treble);

   use type Gtk.Dialog.Gtk_Response_Type;
   --  The dialog response constants are compared with "=".

   Level : array (Channel_Kind) of Level_Range := (others => 5);
   --  The channel levels, set by the slider or the spinbutton of the
   --  channel (not shown yet, cf. the header comment).

   Muted : array (Channel_Kind) of Boolean := (others => False);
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

   --  The Volume slider of the Bass channel (G085, increment 2) and
   --  the view of its level: the handler below keeps the model and
   --  the label in step with the slider, whatever moved it (pointer,
   --  arrow keys, the backend's Value interface set).
   Bass_Adjustment  : Gtk.Adjustment.Gtk_Adjustment;
   Bass_Level_Label : Gtk.Label.Gtk_Label;

   procedure On_Bass_Value_Changed
     (Self : access Gtk.Adjustment.Gtk_Adjustment_Record'Class)
   is
      Value : constant Glib.Gdouble := Self.Get_Value;
   begin
      Level (Bass) := Level_Range (Value);
      Bass_Level_Label.Set_Text ("Bass — level " & Image (Level (Bass)));
   end On_Bass_Value_Changed;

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
   Win.Set_Default_Size (360, 200);

   Gtk.Box.Gtk_New (Main_Box, Gtk.Enums.Orientation_Vertical, 12);
   Main_Box.Set_Margin_Start (12);
   Main_Box.Set_Margin_End (12);
   Main_Box.Set_Margin_Top (12);
   Main_Box.Set_Margin_Bottom (12);
   Win.Set_Child (Main_Box);

   --  The channels, side by side (the spec's layout): each channel is
   --  a vertical box with its region label on top — the slider of the
   --  Bass channel (G085) is named by the label that precedes it in
   --  tree order — then its Volume slider, its Level spinbutton and
   --  its Mute toggle when their vocabulary arrives. The Treble
   --  channel is visual only until then.
   declare
      Channels_Box : Gtk.Box.Gtk_Box;
   begin
      Gtk.Box.Gtk_New (Channels_Box, Gtk.Enums.Orientation_Horizontal, 12);
      for C in Channel_Kind loop
         declare
            Channel_Box : Gtk.Box.Gtk_Box;
            Channel_Label : Gtk.Label.Gtk_Label;
         begin
            Gtk.Box.Gtk_New (Channel_Box, Gtk.Enums.Orientation_Vertical, 6);
            Gtk.Label.Gtk_New
              (Channel_Label, Channel_Name (C) & " — level " & Image (Level (C)));
            Channel_Label.Set_Halign (Gtk.Enums.Align_Start);
            Channel_Box.Append (Channel_Label);
            if C = Bass then
               Bass_Level_Label := Channel_Label;
            end if;

            if C = Bass then
               declare
                  Volume_Label : Gtk.Label.Gtk_Label;
                  Volume_Slider : Gtk.Scale.Gtk_Scale;
               begin
                  Gtk.Label.Gtk_New (Volume_Label, "Volume");
                  Volume_Label.Set_Halign (Gtk.Enums.Align_Start);
                  Channel_Box.Append (Volume_Label);
                  --  The slider's accessible name is set explicitly
                  --  (the GTK 4 bridge does not merge a label into a
                  --  scale), and the adjustment is the model of the
                  --  level: a change from any tier — pointer, arrow
                  --  keys, the backend's Value interface set — runs
                  --  the handler.
                  Gtk.Adjustment.Gtk_New
                    (Bass_Adjustment,
                     Glib.Gdouble (Level (Bass)), 0.0, 10.0, 1.0, 1.0);
                  Gtk.Scale.Gtk_New
                    (Volume_Slider,
                     Gtk.Enums.Orientation_Horizontal, Bass_Adjustment);
                  Set_Accessible_Name (Volume_Slider, "Volume");
                  Bass_Adjustment.On_Value_Changed
                    (On_Bass_Value_Changed'Unrestricted_Access);
                  Channel_Box.Append (Volume_Slider);
               end;
            end if;

            Channels_Box.Append (Channel_Box);
         end;
      end loop;
      Main_Box.Append (Channels_Box);
   end;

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
