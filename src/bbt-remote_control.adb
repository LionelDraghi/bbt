--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.Environment_Variables;
with Ada.Exceptions;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with Ada.Unchecked_Deallocation;
with BBT.Control_Protocol.Frames;
with BBT.Control_Protocol.Messages;
with BBT.Execution_Control;
with BBT.IO;
with BBT.Model.Documents;
with BBT.Model.Scenarios;
with GNAT.Sockets;
with Interfaces;
with Text_Utilities;

package body BBT.Remote_Control is

   use Ada.Strings.Unbounded;
   use BBT.Control_Protocol;
   use type Interfaces.Unsigned_64;

   type Remote_Controller is new BBT.Execution_Control.Controller
     with null record;
   overriding procedure Handle
     (C : in out Remote_Controller;
      E : BBT.Execution_Control.Event);

   The_Controller : aliased Remote_Controller;

   function Location_Line
     (Loc : BBT.IO.Location_Type) return Ada.Text_IO.Count
     renames BBT.IO.Line;
   function Location_Column
     (Loc : BBT.IO.Location_Type) return Ada.Text_IO.Count
     renames BBT.IO.Column;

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

   protected Channel_State is
      procedure Open (New_Socket : GNAT.Sockets.Socket_Type);
      procedure Close;
      function Get_Socket return GNAT.Sockets.Socket_Type;
      function Active return Boolean;
   private
      Socket  : GNAT.Sockets.Socket_Type := GNAT.Sockets.No_Socket;
      Is_Open : Boolean := False;
   end Channel_State;

   protected body Channel_State is

      procedure Open (New_Socket : GNAT.Sockets.Socket_Type) is
      begin
         if Is_Open then
            raise Protocol_Error with "control channel is already open";
         end if;
         Socket  := New_Socket;
         Is_Open := True;
      end Open;

      procedure Close is
      begin
         if Is_Open then
            Is_Open := False;
            Close_No_Error (Socket);
            Socket := GNAT.Sockets.No_Socket;
         end if;
      end Close;

      function Get_Socket return GNAT.Sockets.Socket_Type is (Socket);
      function Active return Boolean is (Is_Open);

   end Channel_State;

   function To_Execution_Scope
     (To : BBT.Control_Protocol.Scope) return BBT.Execution_Control.Scope is
   begin
      case To is
         when Next_Step      => return BBT.Execution_Control.Next_Step;
         when Next_Scenario  => return BBT.Execution_Control.Next_Scenario;
         when Next_Feature   => return BBT.Execution_Control.Next_Feature;
         when Next_File      => return BBT.Execution_Control.Next_File;
      end case;
   end To_Execution_Scope;

   function To_Protocol_Event
     (Kind : BBT.Execution_Control.Event_Kind) return Event_Kind is
   begin
      case Kind is
         when BBT.Execution_Control.Execution_Started =>
            return Execution_Started;
         when BBT.Execution_Control.Before_File =>
            return Before_File;
         when BBT.Execution_Control.Before_Feature =>
            return Before_Feature;
         when BBT.Execution_Control.Before_Scenario =>
            return Before_Scenario;
         when BBT.Execution_Control.Before_Step =>
            return Before_Step;
         when BBT.Execution_Control.After_Step =>
            return After_Step;
         when BBT.Execution_Control.Execution_Finished =>
            return Execution_Finished;
      end case;
   end To_Protocol_Event;

   procedure Drop_Connection;

   task type Command_Reader is
      entry Start;
   end Command_Reader;

   type Command_Reader_Access is access all Command_Reader;
   Reader : Command_Reader_Access := null;
   procedure Free_Reader is new Ada.Unchecked_Deallocation
     (Object => Command_Reader, Name => Command_Reader_Access);

   task body Command_Reader is
   begin
      accept Start;
      declare
         Socket : constant GNAT.Sockets.Socket_Type :=
           Channel_State.Get_Socket;
         Item : BBT.Control_Protocol.Frames.Frame;
         To   : BBT.Control_Protocol.Scope;
         On   : Boolean;
      begin
         loop
            BBT.Control_Protocol.Frames.Receive_Frame (Socket, Item);
            case Item.Header.Kind is
               when Continue_Msg =>
                  BBT.Control_Protocol.Messages.Decode_Continue (Item, To);
                  BBT.Execution_Control.Continue (To_Execution_Scope (To));

               when Finish_Msg =>
                  BBT.Control_Protocol.Messages.Decode_Empty
                    (Item, Finish_Msg);
                  BBT.Execution_Control.Finish;

               when Pause_On_Error_Msg =>
                  BBT.Control_Protocol.Messages.Decode_Pause (Item, On);
                  BBT.Execution_Control.Set_Pause_On_Error (On);

               when Close_Msg =>
                  BBT.Control_Protocol.Messages.Decode_Empty (Item, Close_Msg);
                  Drop_Connection;
                  exit;

               when others =>
                  raise Protocol_Error with "unexpected debugger message";
            end case;
         end loop;
      end;
   exception
      when others =>
         Drop_Connection;
   end Command_Reader;

   procedure Drop_Connection is
   begin
      Channel_State.Close;
      BBT.Execution_Control.Finish;
   end Drop_Connection;

   procedure Send_Item (Item : BBT.Control_Protocol.Frames.Frame) is
   begin
      if Channel_State.Active then
         begin
            BBT.Control_Protocol.Frames.Send_Frame
              (Channel_State.Get_Socket, Item);
         exception
            when Connection_Closed | GNAT.Sockets.Socket_Error =>
               Drop_Connection;
         end;
      end if;
   end Send_Item;

   overriding procedure Handle
     (C : in out Remote_Controller;
      E : BBT.Execution_Control.Event)
   is
      pragma Unreferenced (C);
      Data : Event_Data;
      Item : BBT.Control_Protocol.Frames.Frame;
   begin
      Data.Kind := To_Protocol_Event (E.Kind);
      Data.Location.File := To_Unbounded_String (BBT.IO.File (E.Location));
      Data.Location.Line := U64 (Location_Line (E.Location));
      Data.Location.Column := U64 (Location_Column (E.Location));
      Data.Failed := E.Failed;
      Data.Label := E.Label;
      Data.Feature := E.Feature;
      Data.Is_Background := E.Is_Background;
      BBT.Control_Protocol.Messages.Encode_Event (Item, Data);
      Send_Item (Item);
   end Handle;

   procedure Source_Sink
     (File_Name : String;
      Content   : Text_Utilities.Text)
   is
      Data : Source_Data;
      Item : BBT.Control_Protocol.Frames.Frame;
   begin
      Data.File_Name := To_Unbounded_String (File_Name);
      for Line of Content loop
         Data.Lines.Append (To_Unbounded_String (Line));
      end loop;
      BBT.Control_Protocol.Messages.Encode_Source (Item, Data);
      Send_Item (Item);
   end Source_Sink;

   procedure Terminal_Sink (Line : String) is
      Item : BBT.Control_Protocol.Frames.Frame;
   begin
      BBT.Control_Protocol.Messages.Encode_Output (Item, Line);
      Send_Item (Item);
   end Terminal_Sink;

   procedure Start (Port : Natural) is
   begin
      if Channel_State.Active then
         raise Protocol_Error with "control channel is already active";
      end if;
      if not Ada.Environment_Variables.Exists ("BBT_CONTROL_TOKEN") then
         raise Protocol_Error with "BBT_CONTROL_TOKEN is missing";
      end if;

      declare
         Token  : constant String :=
           Ada.Environment_Variables.Value ("BBT_CONTROL_TOKEN");
         Socket : GNAT.Sockets.Socket_Type;
         Item   : BBT.Control_Protocol.Frames.Frame;
         Ack    : BBT.Control_Protocol.Frames.Frame;
      begin
         GNAT.Sockets.Create_Socket (Socket);
         GNAT.Sockets.Set_Socket_Option
           (Socket, GNAT.Sockets.Socket_Level,
            (Name => GNAT.Sockets.Receive_Timeout, Timeout => 10.0));
         GNAT.Sockets.Set_Socket_Option
           (Socket, GNAT.Sockets.Socket_Level,
            (Name => GNAT.Sockets.Send_Timeout, Timeout => 10.0));
         begin
            GNAT.Sockets.Connect_Socket
              (Socket,
               (GNAT.Sockets.Family_Inet,
                GNAT.Sockets.Inet_Addr ("127.0.0.1"),
                GNAT.Sockets.Port_Type (Port)));
            BBT.Control_Protocol.Messages.Encode_Handshake (Item, Token);
            BBT.Control_Protocol.Frames.Send_Frame (Socket, Item);
            BBT.Control_Protocol.Frames.Receive_Frame (Socket, Ack);
            BBT.Control_Protocol.Messages.Decode_Empty
              (Ack, Handshake_Ack_Msg);
            GNAT.Sockets.Set_Socket_Option
              (Socket, GNAT.Sockets.Socket_Level,
               (Name => GNAT.Sockets.Receive_Timeout,
                Timeout => GNAT.Sockets.Forever));
            GNAT.Sockets.Set_Socket_Option
              (Socket, GNAT.Sockets.Socket_Level,
               (Name => GNAT.Sockets.Send_Timeout,
                Timeout => GNAT.Sockets.Forever));
            Channel_State.Open (Socket);
         exception
            when others =>
               Close_No_Error (Socket);
               raise;
         end;

         BBT.Execution_Control.Set_Source_Listener (Source_Sink'Access);
         BBT.IO.Set_Sink (Terminal_Sink'Access);
         BBT.Execution_Control.Set_Controller (The_Controller'Access);
         Reader := new Command_Reader;
         Reader.Start;
      end;
   exception
      when E : GNAT.Sockets.Socket_Error =>
         Channel_State.Close;
         BBT.Execution_Control.Clear_Controller;
         BBT.Execution_Control.Set_Source_Listener (null);
         BBT.IO.Set_Sink (null);
         raise Protocol_Error with Ada.Exceptions.Exception_Message (E);
      when others =>
         Channel_State.Close;
         BBT.Execution_Control.Clear_Controller;
         BBT.Execution_Control.Set_Source_Listener (null);
         BBT.IO.Set_Sink (null);
         raise;
   end Start;

   procedure Stop is
   begin
      BBT.Execution_Control.Clear_Controller;
      BBT.Execution_Control.Set_Source_Listener (null);
      BBT.IO.Set_Sink (null);
      Channel_State.Close;
      if Reader /= null then
         for I in 1 .. 200 loop
            exit when Reader.all'Terminated;
            delay 0.005;
         end loop;
         if not Reader.all'Terminated then
            abort Reader.all;
         end if;
         for I in 1 .. 200 loop
            exit when Reader.all'Terminated;
            delay 0.005;
         end loop;
         if not Reader.all'Terminated then
            raise Program_Error with "control reader did not stop";
         end if;
         Free_Reader (Reader);
      end if;
   end Stop;

   function Active return Boolean is (Channel_State.Active);

   procedure Send_Model is
      Result : Model_Data;
      Item   : BBT.Control_Protocol.Frames.Frame;

      procedure Add_Scenarios
        (Source : BBT.Model.Scenarios.List;
         Target : in out Scenario_List)
      is
      begin
         for S of Source loop
            if not S.Filtered and then not S.Is_Background then
               Result.Total_Steps :=
                 Result.Total_Steps + U64 (S.Step_List.Length);
               Target.Append
                 (Scenario_Info'
                    (Name => S.Name,
                     Line => U64 (Location_Line (S.Location))));
            end if;
         end loop;
      end Add_Scenarios;
   begin
      if not Active then
         return;
      end if;

      for D of BBT.Model.Documents.Doc_List.all loop
         if not D.Filtered then
            declare
               Info : Document_Info;
            begin
               Info.Name := D.Name;
               Info.Line := U64 (Location_Line (D.Location));
               Add_Scenarios (D.Scenario_List, Info.Direct_Scenarios);

               for F of D.Feature_List loop
                  if not F.Filtered then
                     declare
                        Feature : Feature_Info;
                     begin
                        Feature.Name := F.Name;
                        Feature.Line := U64 (Location_Line (F.Location));
                        Add_Scenarios (F.Scenario_List, Feature.Scenarios);
                        Info.Features.Append (Feature);
                     end;
                  end if;
               end loop;

               Result.Documents.Append (Info);
            end;
         end if;
      end loop;

      BBT.Control_Protocol.Messages.Encode_Model (Item, Result);
      Send_Item (Item);
   end Send_Model;

end BBT.Remote_Control;
