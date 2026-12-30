--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with BBT.Control_Protocol.Frames;

package BBT_Dbg.JSON is

   function Image (Item : BBT.Control_Protocol.Frames.Frame) return String;
   function Error_Image (Message : String) return String;
   function State_Image
     (Status  : String;
      Pause   : Boolean;
      Finished : Boolean) return String;

end BBT_Dbg.JSON;
