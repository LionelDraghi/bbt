-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-- -----------------------------------------------------------------------------

--  The Mixer model of the Adi2 witness: the two channels' levels and
--  the solo state (cf. mixer_model.ads). No widget and no file here:
--  the widget wiring lives in mixer.adb, the persistence in
--  mixer_store.

with Ada.Strings.Fixed;

package body Mixer_Model is

   function Level_Of (C : Channel_Kind) return Level_Range is
   begin
      return Levels (C);
   end Level_Of;

   function Muted_Of (C : Channel_Kind) return Boolean is
   begin
      return Muted (C);
   end Muted_Of;

   function Channel_Name (C : Channel_Kind) return String is
     (case C is
         when Bass   => "Bass",
         when Treble => "Treble");

   function Image (Value : Level_Range) return String is
     (Ada.Strings.Fixed.Trim (Level_Range'Image (Value), Ada.Strings.Left));
   --  The attribute image of a non-negative value is a space and the
   --  digits: trimming the left side is what the readout holds

   function Fresh_App return Boolean is
   begin
      for C in Channel_Kind loop
         if Levels (C) /= Default_Level or else Muted (C) then
            return False;
         end if;
      end loop;
      return True;
   end Fresh_App;

   procedure Set_Level (C : Channel_Kind; Value : Level_Range) is
   begin
      Levels (C) := Value;
   end Set_Level;

   procedure Set_Muted (C : Channel_Kind; Value : Boolean) is
   begin
      Muted (C) := Value;
   end Set_Muted;

   procedure Set_Solo (Option : String) is
   begin
      Solo_Option := Ada.Strings.Unbounded.To_Unbounded_String (Option);
   end Set_Solo;

end Mixer_Model;
