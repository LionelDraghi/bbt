--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with GNAT.Sockets;

package BBT_Dbg.HTTP is

   procedure Start
     (Listener : GNAT.Sockets.Socket_Type;
      Token    : String;
      Port     : Natural)
     with Pre => Port in 1 .. 65535;

   procedure Shutdown;

end BBT_Dbg.HTTP;
