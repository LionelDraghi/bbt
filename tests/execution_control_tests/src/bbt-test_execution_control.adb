--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.Command_Line;
with Ada.Real_Time;
with Ada.Text_IO;
with BBT.Execution_Control;
with BBT.Test_Control_Support;

procedure BBT.Test_Execution_Control is
   use BBT.Execution_Control;
   use BBT.Test_Control_Support;
   use type Ada.Real_Time.Time;

   Failures : Natural := 0;

   procedure Check (Condition : Boolean; Title : String) is
   begin
      if Condition then
         Ada.Text_IO.Put_Line ("ok - " & Title);
      else
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("not ok - " & Title);
      end if;
   end Check;

   Control : Controller_Access := new Test_Controller;

   type Release_Mode is (Continue_Mode, Finish_Mode);

   task type Releaser (Mode : Release_Mode);

   task body Releaser is
   begin
      delay 0.05;
      case Mode is
         when Continue_Mode =>
            Continue (Next_Scenario);
         when Finish_Mode =>
            Finish;
      end case;
   end Releaser;

   procedure Check_Blocking_Continue is
      Started : Ada.Real_Time.Time;
      Elapsed : Duration;
   begin
      declare
         R : Releaser (Continue_Mode);
      begin
         Started := Ada.Real_Time.Clock;
         Halt (Next_Step);
         Elapsed := Ada.Real_Time.To_Duration
           (Ada.Real_Time.Clock - Started);
      end;
      Check (Elapsed >= 0.04, "Halt waits for Continue");
      Check (Stopping_At (Next_Scenario),
             "Continue selects the next scenario scope");
      Check (not Stopping_At (Next_Step),
             "Continue releases the previous step scope");
   end Check_Blocking_Continue;

   procedure Check_Blocking_Finish is
      Started : Ada.Real_Time.Time;
      Elapsed : Duration;
   begin
      declare
         R : Releaser (Finish_Mode);
      begin
         Started := Ada.Real_Time.Clock;
         Halt_On_Error;
         Elapsed := Ada.Real_Time.To_Duration
           (Ada.Real_Time.Clock - Started);
      end;
      Check (Elapsed >= 0.04, "Halt_On_Error waits for Finish");
      Check (not Stopping_On_Error, "Finish disables error stops");
      Check (not Stopping_At (Next_Step)
             and then not Stopping_At (Next_Scenario)
             and then not Stopping_At (Next_Feature)
             and then not Stopping_At (Next_File),
             "Finish releases every remaining scope");
   end Check_Blocking_Finish;

   protected Call_State is
      procedure Complete (Success : Boolean);
      entry Wait_Done;
      function Succeeded return Boolean;
   private
      Done_Flag : Boolean := False;
      Success_Flag : Boolean := False;
   end Call_State;

   protected body Call_State is
      procedure Complete (Success : Boolean) is
      begin
         Success_Flag := Success;
         Done_Flag := True;
      end Complete;

      entry Wait_Done when Done_Flag is
      begin
         null;
      end Wait_Done;

      function Succeeded return Boolean is (Success_Flag);
   end Call_State;

   task type Notify_Call is
      entry Start;
   end Notify_Call;

   task body Notify_Call is
   begin
      accept Start;
      Notify_And_Halt
        (Event'(Kind => Before_Step, others => <>), Next_Step);
      Call_State.Complete (True);
   exception
      when others =>
         Call_State.Complete (False);
   end Notify_Call;

   procedure Check_Continue_During_Notify is
   begin
      Control.Continue_On_Handle := True;
      Set_Controller (Control.all'Access);
      declare
         Call : Notify_Call;
      begin
         Call.Start;
         select
            Call_State.Wait_Done;
            Check (Call_State.Succeeded,
                   "Continue during Notify releases prepared halt");
         or
            delay 1.0;
            Check (False, "Continue during Notify timeout");
            abort Call;
         end select;
      end;
      Clear_Controller;
      Check (not Controls_Execution,
             "Clear_Controller restores non interactive execution");
      Halt (Next_Step);
   end Check_Continue_During_Notify;

begin
   Halt (Next_Step);
   Check (not Controls_Execution,
          "no controller means non interactive execution");

   Set_Controller (Control.all'Access);
   Check (Controls_Execution, "Set_Controller enables interactive mode");
   Check (Stopping_At (Next_Step), "first stop targets the next step");
   Check (Stopping_On_Error, "pause on error is enabled by default");

   Notify (Event'(Kind => Before_Step, others => <>));
   Check (Control.Events = 1, "Notify dispatches to the controller");

   Check_Blocking_Continue;

   Set_Pause_On_Error (False);
   Check (not Stopping_On_Error, "Set_Pause_On_Error clears error stops");
   Halt_On_Error;
   Check (True, "Halt_On_Error returns when error stops are disabled");

   Set_Pause_On_Error (True);
   Check (Stopping_On_Error, "Set_Pause_On_Error restores error stops");
   Check_Blocking_Finish;
   Check_Continue_During_Notify;

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("execution control characterization: PASS");
   else
      Ada.Text_IO.Put_Line ("execution control characterization: FAIL");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end BBT.Test_Execution_Control;
