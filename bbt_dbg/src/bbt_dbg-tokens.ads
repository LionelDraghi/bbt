--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

package BBT_Dbg.Tokens is

   function Generate_Token return String;
   --  Return 32 bytes of operating-system entropy as 64 hexadecimal
   --  characters, in the format accepted by BBT.Control_Protocol.

end BBT_Dbg.Tokens;
