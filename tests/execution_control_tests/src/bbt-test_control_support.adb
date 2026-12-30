--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

package body BBT.Test_Control_Support is

   procedure Handle
     (C : in out Test_Controller;
      E : BBT.Execution_Control.Event)
   is
      pragma Unreferenced (E);
   begin
      C.Events := C.Events + 1;
      if C.Continue_On_Handle then
         BBT.Execution_Control.Continue
           (BBT.Execution_Control.Next_Step);
      end if;
   end Handle;

end BBT.Test_Control_Support;
