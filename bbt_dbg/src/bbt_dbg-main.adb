--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Strings;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with Ada.Unchecked_Deallocation;
with Bbt_Config;
with BBT.Control_Protocol;
with BBT.Control_Protocol.Frames;
with BBT.Control_Protocol.Messages;
with BBT_Dbg.HTTP;
with BBT_Dbg.Session;
with BBT_Dbg.Tokens;
with GNAT.OS_Lib;
with GNAT.Sockets;
with Util.Processes;

procedure BBT_Dbg.Main is
   use Ada.Strings.Unbounded;
   use BBT.Control_Protocol;
   use type GNAT.OS_Lib.Process_Id;
   use type GNAT.OS_Lib.String_Access;
   use type GNAT.Sockets.Selector_Status;

   Engine          : Unbounded_String := Null_Unbounded_String;
   Args            : Util.Processes.Argument_List
     (1 .. Ada.Command_Line.Argument_Count + 1);
   Last            : Natural := 0;
   Process         : Util.Processes.Process;
   Control_Listener : GNAT.Sockets.Socket_Type := GNAT.Sockets.No_Socket;
   HTTP_Listener   : GNAT.Sockets.Socket_Type := GNAT.Sockets.No_Socket;
   Peer            : GNAT.Sockets.Socket_Type := GNAT.Sockets.No_Socket;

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

   task type Engine_Reader is
      entry Start (New_Socket : GNAT.Sockets.Socket_Type);
   end Engine_Reader;
   type Engine_Reader_Access is access Engine_Reader;
   procedure Free_Reader is new Ada.Unchecked_Deallocation
     (Object => Engine_Reader, Name => Engine_Reader_Access);
   Reader : Engine_Reader_Access := null;

   task body Engine_Reader is
      Socket : GNAT.Sockets.Socket_Type;
      Item   : BBT.Control_Protocol.Frames.Frame;
   begin
      accept Start (New_Socket : GNAT.Sockets.Socket_Type) do
         Socket := New_Socket;
      end Start;
      loop
         BBT.Control_Protocol.Frames.Receive_Frame (Socket, Item);
         BBT_Dbg.Session.Publish (Item);
      end loop;
   exception
      when Connection_Closed | GNAT.Sockets.Socket_Error =>
         BBT_Dbg.Session.Engine_Closed;
      when E : Protocol_Error =>
         begin
            BBT_Dbg.Session.Publish_Error (Ada.Exceptions.Exception_Message (E));
         exception
            when others => null;
         end;
         BBT_Dbg.Session.Engine_Closed;
      when E : others =>
         begin
            BBT_Dbg.Session.Publish_Error (Ada.Exceptions.Exception_Message (E));
         exception
            when others => null;
         end;
         BBT_Dbg.Session.Engine_Closed;
   end Engine_Reader;

   procedure Open_HTTP_Listener
     (Socket : out GNAT.Sockets.Socket_Type;
      Port   : out Natural)
   is
   begin
      for Candidate in 8080 .. 8099 loop
         GNAT.Sockets.Create_Socket (Socket);
         begin
            GNAT.Sockets.Set_Socket_Option
              (Socket, GNAT.Sockets.Socket_Level,
               (Name => GNAT.Sockets.Reuse_Address, Enabled => True));
            GNAT.Sockets.Bind_Socket
              (Socket,
               (GNAT.Sockets.Family_Inet,
                GNAT.Sockets.Inet_Addr ("127.0.0.1"),
                GNAT.Sockets.Port_Type (Candidate)));
            GNAT.Sockets.Listen_Socket (Socket, Length => 8);
            Port := Candidate;
            return;
         exception
            when GNAT.Sockets.Socket_Error =>
               Close_No_Error (Socket);
         end;
      end loop;
      raise Protocol_Error with "no free debugger HTTP port in 8080 .. 8099";
   end Open_HTTP_Listener;

   procedure Open_Browser (URL : String) is
      Program : constant String :=
        (if Bbt_Config.Alire_Host_OS = "windows" then "cmd.exe"
         elsif Bbt_Config.Alire_Host_OS = "darwin" then "open"
         else "xdg-open");
      Full_Path : constant GNAT.OS_Lib.String_Access :=
        GNAT.OS_Lib.Locate_Exec_On_Path (Program);
      Browser_Args : GNAT.OS_Lib.Argument_List (1 .. 4);
      Last_Arg     : Natural := 0;
      Pid          : GNAT.OS_Lib.Process_Id;
   begin
      if Full_Path = null then
         raise Program_Error with "cannot find " & Program;
      end if;

      if Bbt_Config.Alire_Host_OS = "windows" then
         Browser_Args (1) := new String'("/c");
         Browser_Args (2) := new String'("start");
         Browser_Args (3) := new String'("");
         Browser_Args (4) := new String'(URL);
         Last_Arg := 4;
      else
         Browser_Args (1) := new String'(URL);
         Last_Arg := 1;
      end if;

      Pid := GNAT.OS_Lib.Non_Blocking_Spawn
        (Full_Path.all, Browser_Args (1 .. Last_Arg));
      if Pid = GNAT.OS_Lib.Invalid_Pid then
         raise Program_Error with "cannot spawn " & Program;
      end if;
   end Open_Browser;
begin
   for I in 1 .. Ada.Command_Line.Argument_Count loop
      declare
         Arg : constant String := Ada.Command_Line.Argument (I);
      begin
         if Ada.Strings.Fixed.Index (Arg, "--engine=") = 1 then
            Engine := To_Unbounded_String
              (Arg (Ada.Strings.Fixed.Index (Arg, "=") + 1 .. Arg'Last));
         elsif Arg /= "--gui" then
            Last := Last + 1;
            Args (Last) := new String'(Arg);
         end if;
      end;
   end loop;

   if Length (Engine) = 0 then
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "bbt_dbg: --engine=<path> is required");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      return;
   end if;

   declare
      Token       : constant String := BBT_Dbg.Tokens.Generate_Token;
      Browser_Token : constant String := BBT_Dbg.Tokens.Generate_Token;
      Address     : GNAT.Sockets.Sock_Addr_Type;
      Status      : GNAT.Sockets.Selector_Status;
      Control_Port : Natural;
      HTTP_Port   : Natural;
      Item        : BBT.Control_Protocol.Frames.Frame;
      Command     : BBT.Control_Protocol.Frames.Frame;
      Code        : Integer;
      URL         : Unbounded_String;
   begin
      GNAT.Sockets.Create_Socket (Control_Listener);
      GNAT.Sockets.Set_Socket_Option
        (Control_Listener, GNAT.Sockets.Socket_Level,
         (Name => GNAT.Sockets.Reuse_Address, Enabled => True));
      GNAT.Sockets.Bind_Socket
        (Control_Listener,
         (GNAT.Sockets.Family_Inet,
          GNAT.Sockets.Inet_Addr ("127.0.0.1"),
          0));
      GNAT.Sockets.Listen_Socket (Control_Listener, Length => 1);
      Address := GNAT.Sockets.Get_Socket_Name (Control_Listener);
      Control_Port := Natural (Address.Port);

      Last := Last + 1;
      Args (Last) := new String'
        ("--control=" &
         Ada.Strings.Fixed.Trim (Control_Port'Image, Ada.Strings.Both));

      Util.Processes.Set_Shell (Process, "");
      Util.Processes.Set_Default_Environment (Process);
      Util.Processes.Set_Environment
        (Process, "BBT_CONTROL_TOKEN", Token);
      Util.Processes.Spawn
        (Process,
         Command   => To_String (Engine),
         Arguments => Args (1 .. Last));

      GNAT.Sockets.Accept_Socket
        (Control_Listener, Peer, Address, 10.0, null, Status);
      if Status /= GNAT.Sockets.Completed then
         raise Protocol_Error with "engine connection timeout";
      end if;
      GNAT.Sockets.Set_Socket_Option
        (Peer, GNAT.Sockets.Socket_Level,
         (Name => GNAT.Sockets.Receive_Timeout, Timeout => 10.0));
      GNAT.Sockets.Set_Socket_Option
        (Peer, GNAT.Sockets.Socket_Level,
         (Name => GNAT.Sockets.Send_Timeout, Timeout => 10.0));
      GNAT.Sockets.Close_Socket (Control_Listener);
      Control_Listener := GNAT.Sockets.No_Socket;

      BBT.Control_Protocol.Frames.Receive_Frame (Peer, Item);
      declare
         Received_Token : Unbounded_String;
      begin
         BBT.Control_Protocol.Messages.Decode_Handshake (Item, Received_Token);
         if Received_Token /= Token then
            BBT.Control_Protocol.Messages.Encode_Error
              (Command, "invalid session token");
            BBT.Control_Protocol.Frames.Send_Frame (Peer, Command);
            raise Protocol_Error with "invalid engine session token";
         end if;
      end;

      BBT.Control_Protocol.Messages.Encode_Empty
        (Command, Handshake_Ack_Msg);
      BBT.Control_Protocol.Frames.Send_Frame (Peer, Command);
      GNAT.Sockets.Set_Socket_Option
        (Peer, GNAT.Sockets.Socket_Level,
         (Name => GNAT.Sockets.Receive_Timeout,
          Timeout => GNAT.Sockets.Forever));
      GNAT.Sockets.Set_Socket_Option
        (Peer, GNAT.Sockets.Socket_Level,
         (Name => GNAT.Sockets.Send_Timeout,
          Timeout => GNAT.Sockets.Forever));
      BBT_Dbg.Session.Open_Engine (Peer);

      Open_HTTP_Listener (HTTP_Listener, HTTP_Port);
      URL := To_Unbounded_String
        ("http://127.0.0.1:" &
         Ada.Strings.Fixed.Trim (HTTP_Port'Image, Ada.Strings.Both) &
         "/" & Browser_Token & "/");
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "Debug session on " & To_String (URL));
      begin
         Open_Browser (To_String (URL));
      exception
         when E : others =>
            Ada.Text_IO.Put_Line
              (Ada.Text_IO.Standard_Error,
               "Warning: cannot open the browser automatically: " &
               Ada.Exceptions.Exception_Message (E));
      end;

      BBT_Dbg.HTTP.Start (HTTP_Listener, Browser_Token, HTTP_Port);
      Reader := new Engine_Reader;
      Reader.Start (Peer);

      while not BBT_Dbg.Session.Done loop
         delay 0.01;
      end loop;
      Util.Processes.Wait (Process);
      Code := Util.Processes.Get_Exit_Status (Process);
      if Code < 0 then
         raise Program_Error with "invalid engine exit status";
      end if;

      delay 0.5;
      BBT_Dbg.HTTP.Shutdown;
      Close_No_Error (Peer);
      if Reader /= null then
         while not Reader.all'Terminated loop
            delay 0.005;
         end loop;
         Free_Reader (Reader);
      end if;
      Ada.Command_Line.Set_Exit_Status
        (Ada.Command_Line.Exit_Status (Code mod 256));
   end;
exception
   when E : others =>
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "bbt_dbg: " & Ada.Exceptions.Exception_Message (E));
      BBT_Dbg.HTTP.Shutdown;
      Close_No_Error (Peer);
      Close_No_Error (Control_Listener);
      Close_No_Error (HTTP_Listener);
      if Util.Processes.Is_Running (Process) then
         begin
            Util.Processes.Stop (Process);
            Util.Processes.Wait (Process);
         exception
            when others => null;
         end;
      end if;
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
end BBT_Dbg.Main;
