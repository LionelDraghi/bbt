-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-- -----------------------------------------------------------------------------

--  The Mixer model of the Adi2 witness: the two channels, their levels,
--  their mute state and the solo state (cf. ../Mixer.md). No widget and
--  no file here: the widget wiring lives in mixer.adb, the persistence
--  in mixer_store.

with Ada.Strings.Unbounded;
use Ada.Strings.Unbounded;

package Mixer_Model is

   type Channel_Kind is (Bass, Treble);
   type Level_Range  is range 0 .. 10;

   Default_Level : constant Level_Range := 5;
   --  The level of a fresh channel: both channels, the spec's
   --  Functionality section

   type Levels_Array is array (Channel_Kind) of Level_Range;

   Levels      : Levels_Array := [others => Default_Level];
   Muted       : array (Channel_Kind) of Boolean := [others => False];
   Solo_Option : Unbounded_String := To_Unbounded_String ("none");
   --  The solo state the model persists: 'none' is the released state,
   --  and one exclusive option is active at a time (choosing Bass
   --  releases Treble and None)

   --  Queries ---------------------------------------------------------------

   function Level_Of (C : Channel_Kind) return Level_Range;
   --  The channel's level, the one both projections show

   function Muted_Of (C : Channel_Kind) return Boolean;
   --  Whether the channel is muted: its own state, independent of the
   --  other channel's

   function Channel_Name (C : Channel_Kind) return String;
   --  The name the spec's naming contract gives the channel, and the
   --  one its region carries

   function Image (Value : Level_Range) return String;
   --  The level without the leading space an attribute image carries,
   --  the form the readout and the state file both hold

   function Fresh_App return Boolean;
   --  Whether no level left the default its fresh app starts with and
   --  no channel is muted

   --  Commands --------------------------------------------------------------

   procedure Set_Level (C : Channel_Kind; Value : Level_Range);
   --  The model's own mutation: the caller's the intent (G085, G090),
   --  the range's the clamp

   procedure Set_Muted (C : Channel_Kind; Value : Boolean);
   --  The mute toggle's mutation, the one the persisted 'M' line holds

   procedure Set_Solo (Option : String);
   --  The solo state as the state file spells it

end Mixer_Model;
