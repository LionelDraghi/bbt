-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-- -----------------------------------------------------------------------------

--  The witness persistence of the Adi2 Mixer, in the format the other
--  implementations use (cf. ../Mixer.md): one 'C <channel> <level>'
--  line per channel, an 'M <channel>' line for a muted one (absent when
--  unmuted), plus a 'S <option>' line for the solo state ('none' on a
--  fresh app). Written when the confirmation is accepted, never on
--  exit: an unconfirmed change is lost, and a restart shows the last
--  accepted model.

package Mixer_Store is

   State_File_Name : constant String := "mixer.state";

   procedure Load;
   --  Reads State_File_Name into the model; a missing or unreadable
   --  file leaves the fresh app as it is

   procedure Save;
   --  Writes State_File_Name, even with nothing to announce: the
   --  model's state is persisted as it stands, so that closing the
   --  window never loses an acknowledged change

end Mixer_Store;
