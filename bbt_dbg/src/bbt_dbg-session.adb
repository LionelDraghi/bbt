--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with BBT.Control_Protocol.Messages;
with BBT_Dbg.JSON;

package body BBT_Dbg.Session is

   use Ada.Strings.Unbounded;
   use BBT.Control_Protocol;
   use type GNAT.Sockets.Socket_Type;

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

   protected State is
      procedure Open_Engine (Socket : GNAT.Sockets.Socket_Type);
      procedure Publish
        (Item : BBT.Control_Protocol.Frames.Frame;
         Data : String);
      procedure Publish_Error (Data : String);
      procedure Send
        (Item   : BBT.Control_Protocol.Frames.Frame;
         Status : String);
      procedure Open_Client
        (Socket     : GNAT.Sockets.Socket_Type;
         Generation : out Positive);
      function Events_After
        (Last       : Natural;
         Generation : Positive) return Event_List;
      function Is_Current (Generation : Positive) return Boolean;
      procedure Client_Closed (Generation : Positive);
      procedure Release_If_Closed (Generation : Positive);
      procedure Engine_Closed;
      function Done return Boolean;
      procedure Shutdown;
   private
      procedure Append_Data (Data : String);

      Engine_Socket  : GNAT.Sockets.Socket_Type := GNAT.Sockets.No_Socket;
      Engine_Is_Open : Boolean := False;
      Done_Flag      : Boolean := False;
      History        : Event_List;
      Active_Client  : GNAT.Sockets.Socket_Type := GNAT.Sockets.No_Socket;
      Generation_Id  : Positive := 1;
      Status_Text    : Unbounded_String := To_Unbounded_String ("Connecting");
      Pause_State    : Boolean := True;
      Finished_State : Boolean := False;
   end State;

   protected body State is

      procedure Append_Data (Data : String) is
      begin
         History.Append
           (Event_Record'
              (Id   => Positive (Natural (History.Length) + 1),
               Data => To_Unbounded_String (Data)));
      end Append_Data;

      procedure Open_Engine (Socket : GNAT.Sockets.Socket_Type) is
      begin
         Engine_Socket  := Socket;
         Engine_Is_Open := True;
         Done_Flag      := False;
      end Open_Engine;

      procedure Publish
        (Item : BBT.Control_Protocol.Frames.Frame;
         Data : String)
      is
      begin
         if Item.Header.Kind = Event_Msg then
            declare
               Event : Event_Data;
            begin
               BBT.Control_Protocol.Messages.Decode_Event (Item, Event);
               case Event.Kind is
                  when Execution_Started =>
                     Status_Text := To_Unbounded_String ("Execution started");
                  when Before_File =>
                     Status_Text := To_Unbounded_String ("paused on file");
                  when Before_Feature =>
                     Status_Text := To_Unbounded_String ("paused on feature");
                  when Before_Scenario =>
                     Status_Text := To_Unbounded_String ("paused on scenario");
                  when Before_Step =>
                     Status_Text := To_Unbounded_String ("paused on step");
                  when After_Step =>
                     if Event.Failed
                       and then Pause_State
                       and then not Finished_State
                     then
                        Status_Text := To_Unbounded_String
                          ("paused after failed step");
                     end if;
                  when Execution_Finished =>
                     Status_Text := To_Unbounded_String ("Execution finished");
               end case;
            end;
         end if;
         Append_Data (Data);
      end Publish;

      procedure Publish_Error (Data : String) is
      begin
         Append_Data (Data);
      end Publish_Error;

      procedure Send
        (Item   : BBT.Control_Protocol.Frames.Frame;
         Status : String)
      is
      begin
         if not Engine_Is_Open then
            raise Connection_Closed with "engine channel is closed";
         end if;
         BBT.Control_Protocol.Frames.Send_Frame (Engine_Socket, Item);

         if Status'Length > 0 then
            Status_Text := To_Unbounded_String (Status);
         end if;
         case Item.Header.Kind is
            when Pause_On_Error_Msg =>
               declare
                  On : Boolean;
               begin
                  BBT.Control_Protocol.Messages.Decode_Pause (Item, On);
                  Pause_State := On;
               end;
            when Finish_Msg =>
               Finished_State := True;
            when Close_Msg =>
               Finished_State := True;
            when others =>
               null;
         end case;
         Append_Data
           (BBT_Dbg.JSON.State_Image
              (To_String (Status_Text), Pause_State, Finished_State));
      end Send;

      procedure Open_Client
        (Socket     : GNAT.Sockets.Socket_Type;
         Generation : out Positive)
      is
      begin
         Close_No_Error (Active_Client);
         Generation_Id := Generation_Id + 1;
         Active_Client := Socket;
         Generation := Generation_Id;
      end Open_Client;

      function Events_After
        (Last       : Natural;
         Generation : Positive) return Event_List
      is
      begin
         if Generation /= Generation_Id
           or else Last >= Natural (History.Length)
         then
            return Event_Lists.Empty_Vector;
         end if;
         declare
            Result : Event_List;
         begin
            for I in Positive (Last + 1) .. Positive (History.Length) loop
               Result.Append (History (I));
            end loop;
            return Result;
         end;
      end Events_After;

      function Is_Current (Generation : Positive) return Boolean is
        (Generation = Generation_Id);

      procedure Client_Closed (Generation : Positive) is
      begin
         if Generation = Generation_Id then
            Active_Client := GNAT.Sockets.No_Socket;
         end if;
      end Client_Closed;

      procedure Release_If_Closed (Generation : Positive) is
         Item : BBT.Control_Protocol.Frames.Frame;
      begin
         if Generation = Generation_Id
           and then Active_Client = GNAT.Sockets.No_Socket
           and then Engine_Is_Open
           and then not Done_Flag
         then
            BBT.Control_Protocol.Messages.Encode_Empty (Item, Finish_Msg);
            BBT.Control_Protocol.Frames.Send_Frame (Engine_Socket, Item);
            Finished_State := True;
            Status_Text := To_Unbounded_String
              ("running to the end, no more stops");
            Append_Data
              (BBT_Dbg.JSON.State_Image
                 (To_String (Status_Text), Pause_State, Finished_State));
         end if;
      end Release_If_Closed;

      procedure Engine_Closed is
      begin
         Done_Flag := True;
         Engine_Is_Open := False;
         Close_No_Error (Engine_Socket);
         Engine_Socket := GNAT.Sockets.No_Socket;
      end Engine_Closed;

      function Done return Boolean is (Done_Flag);

      procedure Shutdown is
      begin
         Generation_Id := Generation_Id + 1;
         Close_No_Error (Active_Client);
         Active_Client := GNAT.Sockets.No_Socket;
         Close_No_Error (Engine_Socket);
         Engine_Socket := GNAT.Sockets.No_Socket;
         Engine_Is_Open := False;
         Done_Flag := True;
      end Shutdown;

   end State;

   procedure Open_Engine (Socket : GNAT.Sockets.Socket_Type) is
   begin
      State.Open_Engine (Socket);
   end Open_Engine;

   procedure Publish (Item : BBT.Control_Protocol.Frames.Frame) is
   begin
      State.Publish (Item, BBT_Dbg.JSON.Image (Item));
   end Publish;

   procedure Publish_Error (Message : String) is
   begin
      State.Publish_Error (BBT_Dbg.JSON.Error_Image (Message));
   end Publish_Error;

   procedure Send_Command
     (Item   : BBT.Control_Protocol.Frames.Frame;
      Status : String)
   is
   begin
      State.Send (Item, Status);
   end Send_Command;

   procedure Open_Client
     (Socket     : GNAT.Sockets.Socket_Type;
      Generation : out Positive)
   is
   begin
      State.Open_Client (Socket, Generation);
   end Open_Client;

   function Events_After
     (Last       : Natural;
      Generation : Positive) return Event_List
   is
   begin
      return State.Events_After (Last, Generation);
   end Events_After;

   function Is_Current (Generation : Positive) return Boolean is
     (State.Is_Current (Generation));

   procedure Client_Closed (Generation : Positive) is
   begin
      State.Client_Closed (Generation);
   end Client_Closed;

   procedure Release_If_Closed (Generation : Positive) is
   begin
      State.Release_If_Closed (Generation);
   end Release_If_Closed;

   procedure Engine_Closed is
   begin
      State.Engine_Closed;
   end Engine_Closed;

   function Done return Boolean is (State.Done);

   procedure Shutdown is
   begin
      State.Shutdown;
   end Shutdown;

end BBT_Dbg.Session;
