--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with BBT.Execution_Control;

private package BBT.Test_Control_Support is

   type Test_Controller is new BBT.Execution_Control.Controller with record
      Events : Natural := 0;
      Continue_On_Handle : Boolean := False;
   end record;

   type Controller_Access is access all Test_Controller;

   overriding
   procedure Handle
     (C : in out Test_Controller;
      E : BBT.Execution_Control.Event);

end BBT.Test_Control_Support;
