--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

--  Remote execution controller used when the optional debugger launched
--  this engine with --control=<port>. Normal runs never call this package.

private package BBT.Remote_Control is

   procedure Start (Port : Natural) with Pre => Port in 1 .. 65535;
   --  Connect to the loopback debugger listener, authenticate with
   --  BBT_CONTROL_TOKEN, and register the remote controller and sinks.
   --  Protocol_Error reports connection, handshake and token failures.

   procedure Stop;
   --  Unregister the controller and sinks, and close the control channel.
   --  Loss of the channel releases a halted engine with
   --  Execution_Control.Finish.

   function Active return Boolean;

   procedure Send_Model;
   --  Send the filtered document tree and its progress total after analysis.

end BBT.Remote_Control;
