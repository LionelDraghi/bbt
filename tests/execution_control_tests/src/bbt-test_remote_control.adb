--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.Command_Line;
with Ada.Containers;
with Ada.Directories;
with Ada.Environment_Variables;
with Ada.Exceptions;
with Ada.Real_Time;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with BBT.Control_Protocol;
with BBT.Control_Protocol.Frames;
with BBT.Control_Protocol.Messages;
with BBT.Execution_Control;
with BBT.IO;
with BBT.Remote_Control;
with GNAT.Sockets;
with Interfaces;
with Text_Utilities;

procedure BBT.Test_Remote_Control is
   use Ada.Strings.Unbounded;
   use BBT.Control_Protocol;
   use type Ada.Containers.Count_Type;
   use type Ada.Real_Time.Time;
   use type GNAT.Sockets.Selector_Status;
   use type Interfaces.Unsigned_64;

   Token : constant String :=
     "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";
   Listener : GNAT.Sockets.Socket_Type := GNAT.Sockets.No_Socket;

   protected Test_State is
      procedure Check (Condition : Boolean; Title : String);
      procedure Set_Done;
      entry Wait_Done;
      function Failures return Natural;
   private
      Failure_Count : Natural := 0;
      Is_Done       : Boolean := False;
   end Test_State;

   protected body Test_State is
      procedure Check (Condition : Boolean; Title : String) is
      begin
         if Condition then
            Ada.Text_IO.Put_Line ("ok - " & Title);
         else
            Failure_Count := Failure_Count + 1;
            Ada.Text_IO.Put_Line ("not ok - " & Title);
         end if;
      end Check;

      procedure Set_Done is
      begin
         Is_Done := True;
      end Set_Done;

      entry Wait_Done when Is_Done is
      begin
         null;
      end Wait_Done;

      function Failures return Natural is (Failure_Count);
   end Test_State;

   procedure Check (Condition : Boolean; Title : String) is
   begin
      Test_State.Check (Condition, Title);
   end Check;

   procedure Close_No_Error (Socket : GNAT.Sockets.Socket_Type) is
   begin
      begin
         GNAT.Sockets.Shutdown_Socket (Socket);
      exception
         when GNAT.Sockets.Socket_Error => null;
      end;
      begin
         GNAT.Sockets.Close_Socket (Socket);
      exception
         when GNAT.Sockets.Socket_Error => null;
      end;
   end Close_No_Error;

   task type Fake_Debugger is
      entry Start;
   end Fake_Debugger;

   task body Fake_Debugger is
      Peer    : GNAT.Sockets.Socket_Type := GNAT.Sockets.No_Socket;
      Address : GNAT.Sockets.Sock_Addr_Type;
      Status  : GNAT.Sockets.Selector_Status;
      Item    : BBT.Control_Protocol.Frames.Frame;
      Command : BBT.Control_Protocol.Frames.Frame;
   begin
      accept Start;
      GNAT.Sockets.Accept_Socket
        (Listener, Peer, Address, 2.0, null, Status);
      if Status /= GNAT.Sockets.Completed then
         raise Protocol_Error with "fake debugger accept timeout";
      end if;

      BBT.Control_Protocol.Frames.Receive_Frame (Peer, Item);
      declare
         Received_Token : Unbounded_String;
      begin
         BBT.Control_Protocol.Messages.Decode_Handshake
           (Item, Received_Token);
         Check (To_String (Received_Token) = Token,
                "remote handshake carries the session token");
      end;
      BBT.Control_Protocol.Messages.Encode_Empty
        (Command, Handshake_Ack_Msg);
      BBT.Control_Protocol.Frames.Send_Frame (Peer, Command);

      BBT.Control_Protocol.Frames.Receive_Frame (Peer, Item);
      declare
         Source : Source_Data;
      begin
         BBT.Control_Protocol.Messages.Decode_Source (Item, Source);
         Check (To_String (Source.File_Name) = "scenario.md"
                and then Source.Lines.Length = 3
                and then To_String (Source.Lines (1)) = "first"
                and then To_String (Source.Lines (2)) = ""
                and then To_String (Source.Lines (3)) = "third",
                "source listener forwards verbatim lines");
      end;

      BBT.Control_Protocol.Frames.Receive_Frame (Peer, Item);
      declare
         Output : Unbounded_String;
      begin
         BBT.Control_Protocol.Messages.Decode_Output (Item, Output);
         Check (To_String (Output) = "remote output",
                "IO sink forwards terminal output");
      end;

      BBT.Control_Protocol.Frames.Receive_Frame (Peer, Item);
      declare
         Event : Event_Data;
      begin
         BBT.Control_Protocol.Messages.Decode_Event (Item, Event);
         Check (Event.Kind = Before_Step
                and then To_String (Event.Location.File) = "scenario.md"
                and then Event.Location.Line = 12
                and then Event.Location.Column = 4
                and then Event.Failed
                and then To_String (Event.Label) = "step"
                and then To_String (Event.Feature) = "feature"
                and then Event.Is_Background,
                "controller forwards the complete event");
      end;

      BBT.Control_Protocol.Frames.Receive_Frame (Peer, Item);
      declare
         Model : Model_Data;
      begin
         BBT.Control_Protocol.Messages.Decode_Model (Item, Model);
         Check (Model.Total_Steps = 0 and then Model.Documents.Is_Empty,
                "model message follows analysis");
      end;

      delay 0.10;
      BBT.Control_Protocol.Messages.Encode_Continue
        (Command, Next_Scenario);
      BBT.Control_Protocol.Frames.Send_Frame (Peer, Command);
      BBT.Control_Protocol.Messages.Encode_Pause (Command, False);
      BBT.Control_Protocol.Frames.Send_Frame (Peer, Command);

      BBT.Control_Protocol.Frames.Receive_Frame (Peer, Item);
      declare
         Event : Event_Data;
      begin
         BBT.Control_Protocol.Messages.Decode_Event (Item, Event);
         Check (To_String (Event.Label) = "release",
                "fake debugger receives the release trigger");
      end;

      delay 0.15;
      BBT.Control_Protocol.Messages.Encode_Empty (Command, Close_Msg);
      BBT.Control_Protocol.Frames.Send_Frame (Peer, Command);
      Close_No_Error (Peer);
      Test_State.Set_Done;
   exception
      when E : others =>
         Check (False, "fake debugger: "
                & Ada.Exceptions.Exception_Message (E));
         Close_No_Error (Peer);
         Test_State.Set_Done;
   end Fake_Debugger;

   Fake : Fake_Debugger;

   procedure Wait_For_Pause_Clear is
   begin
      for I in 1 .. 200 loop
         exit when not BBT.Execution_Control.Stopping_On_Error;
         delay 0.01;
      end loop;
   end Wait_For_Pause_Clear;

   Address : GNAT.Sockets.Sock_Addr_Type;
   Content : Text_Utilities.Text;
   Started : Ada.Real_Time.Time;
   Elapsed : Duration;
begin
   BBT.IO.Set_Reference_Directory (Ada.Directories.Current_Directory);
   GNAT.Sockets.Create_Socket (Listener);
   GNAT.Sockets.Bind_Socket
     (Listener,
      (GNAT.Sockets.Family_Inet,
       GNAT.Sockets.Inet_Addr ("127.0.0.1"),
       0));
   GNAT.Sockets.Listen_Socket (Listener);
   Address := GNAT.Sockets.Get_Socket_Name (Listener);
   Ada.Environment_Variables.Set ("BBT_CONTROL_TOKEN", Token);
   Fake.Start;

   BBT.Remote_Control.Start (Natural (Address.Port));
   Check (BBT.Remote_Control.Active, "remote controller connects");

   Content.Append ("first");
   Content.Append ("");
   Content.Append ("third");
   BBT.Execution_Control.Set_Source ("scenario.md", Content);
   BBT.IO.Put_Line ("remote output");
   BBT.Execution_Control.Notify
     ((Kind         => BBT.Execution_Control.Before_Step,
      Location      => BBT.IO.Location ("scenario.md", 12, 4),
      Failed        => True,
      Label         => To_Unbounded_String ("step"),
      Feature       => To_Unbounded_String ("feature"),
      Is_Background => True));
   BBT.Remote_Control.Send_Model;

   Started := Ada.Real_Time.Clock;
   BBT.Execution_Control.Halt (BBT.Execution_Control.Next_Step);
   Elapsed := Ada.Real_Time.To_Duration
     (Ada.Real_Time.Clock - Started);
   Check (Elapsed >= 0.05, "Continue releases a blocking halt");
   Check (BBT.Execution_Control.Stopping_At
            (BBT.Execution_Control.Next_Scenario),
          "Continue selects the requested remote scope");

   Wait_For_Pause_Clear;
   Check (not BBT.Execution_Control.Stopping_On_Error,
          "remote pause command updates the control state");

   BBT.Execution_Control.Notify
     ((Kind    => BBT.Execution_Control.Before_Step,
      Location => BBT.IO.Location ("scenario.md", 13, 1),
      Label    => To_Unbounded_String ("release"),
      others   => <>));
   Started := Ada.Real_Time.Clock;
   BBT.Execution_Control.Halt (BBT.Execution_Control.Next_Scenario);
   Elapsed := Ada.Real_Time.To_Duration
     (Ada.Real_Time.Clock - Started);
   Check (Elapsed >= 0.05, "channel close releases a halted engine");
   Check (not BBT.Execution_Control.Stopping_At
            (BBT.Execution_Control.Next_Scenario)
          and then not BBT.Execution_Control.Stopping_On_Error,
          "channel close finishes the remaining run");

   BBT.Remote_Control.Stop;
   Check (not BBT.Remote_Control.Active, "Stop closes the channel");
   Check (not BBT.Execution_Control.Controls_Execution,
          "Stop clears the execution controller");

   select
      Test_State.Wait_Done;
      Check (True, "fake debugger completed");
   or
      delay 2.0;
      Check (False, "fake debugger completion timeout");
      abort Fake;
   end select;
   Close_No_Error (Listener);

   if Test_State.Failures = 0 then
      Ada.Text_IO.Put_Line ("remote control tests: PASS");
   else
      Ada.Text_IO.Put_Line ("remote control tests: FAIL");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
exception
   when E : others =>
      Check (False, "remote control test exception: "
             & Ada.Exceptions.Exception_Message (E));
      BBT.Remote_Control.Stop;
      Close_No_Error (Listener);
      abort Fake;
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
end BBT.Test_Remote_Control;
