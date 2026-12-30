--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.Characters.Latin_1;
with Ada.Command_Line;
with Ada.Directories;
with Ada.Exceptions;
with Ada.IO_Exceptions;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Strings;
with Ada.Strings.Fixed;
with Ada.Strings.Maps.Constants;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with Ada.Unchecked_Deallocation;
with BBT.Control_Protocol;
with BBT.Control_Protocol.Frames;
with BBT.Control_Protocol.Messages;
with BBT_Dbg.Session;
with GNAT.OS_Lib;
with GNAT.Traceback.Symbolic;

package body BBT_Dbg.HTTP is

   use Ada.Strings.Unbounded;
   use BBT.Control_Protocol;
   use type Ada.Directories.File_Kind;
   use type Ada.Directories.File_Size;
   use type Ada.Streams.Stream_Element_Offset;
   use type GNAT.OS_Lib.String_Access;

   CR : constant Character := Ada.Characters.Latin_1.CR;
   LF : constant Character := Ada.Characters.Latin_1.LF;
   LF_String   : constant String := [1 => LF];
   Header_End  : constant String := CR & LF & CR & LF;
   Line_End    : constant String := [1 => LF] & LF;

   Server_Listener : GNAT.Sockets.Socket_Type := GNAT.Sockets.No_Socket;
   Current_Socket  : GNAT.Sockets.Socket_Type := GNAT.Sockets.No_Socket;
   Session_Token   : Unbounded_String;
   Server_Port     : Natural := 8080;
   Asset_Root      : Unbounded_String;

   function Executable_Directory return String is
      Command : constant String := Ada.Command_Line.Command_Name;
      Path    : GNAT.OS_Lib.String_Access;
      Result  : Unbounded_String;
   begin
      if Ada.Strings.Fixed.Index (Command, "/") = 0
        and then Ada.Strings.Fixed.Index (Command, "\") = 0
      then
         Path := GNAT.OS_Lib.Locate_Exec_On_Path (Command);
         if Path /= null then
            Result := To_Unbounded_String
              (Ada.Directories.Containing_Directory (Path.all));
         end if;
      else
         Result := To_Unbounded_String
           (Ada.Directories.Containing_Directory (Command));
      end if;

      if Length (Result) = 0 then
         return ".";
      end if;
      return To_String (Result);
   end Executable_Directory;

   function Has_Assets (Root : String) return Boolean is
      Boot : constant String := Root & "/html/boot.html";
   begin
      return Ada.Directories.Exists (Boot)
        and then Ada.Directories.Kind (Boot) = Ada.Directories.Ordinary_File;
   end Has_Assets;

   function Select_Asset_Root return Unbounded_String is
      Directory : constant String := Executable_Directory;
      Installed : constant String := Directory & "/../share/bbt_dbg";
   begin
      if Has_Assets (Directory) then
         return To_Unbounded_String (Directory);
      elsif Has_Assets (Installed) then
         return To_Unbounded_String (Installed);
      end if;

      raise Protocol_Error with
        "bbt_dbg assets not found: expected html/boot.html next to " &
        "the executable or in ../share/bbt_dbg";
   end Select_Asset_Root;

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

   procedure Write_All
     (Socket : GNAT.Sockets.Socket_Type;
      Item   : String)
   is
      Chunk_Size : constant Positive := 8192;
      Chunk      : Ada.Streams.Stream_Element_Array
        (1 .. Ada.Streams.Stream_Element_Offset (Chunk_Size));
      Position   : Natural := Item'First;
      Count      : Natural;
      Offset     : Natural;
      Last       : Ada.Streams.Stream_Element_Offset;
   begin
      while Position <= Item'Last loop
         Count := Natural'Min (Chunk_Size, Item'Last - Position + 1);
         for I in 0 .. Count - 1 loop
            Chunk (Ada.Streams.Stream_Element_Offset (I + 1)) :=
              Ada.Streams.Stream_Element (Character'Pos (Item (Position + I)));
         end loop;

         Offset := 1;
         while Offset <= Count loop
            GNAT.Sockets.Send_Socket
              (Socket,
               Chunk (Ada.Streams.Stream_Element_Offset (Offset)
                      .. Ada.Streams.Stream_Element_Offset (Count)),
               Last);
            if Last < Ada.Streams.Stream_Element_Offset (Offset) then
               raise Connection_Closed with "HTTP connection closed while writing";
            end if;
            Offset := Natural (Last) + 1;
         end loop;
         Position := Position + Count;
      end loop;
   end Write_All;

   type Request is record
      Method  : Unbounded_String;
      Path    : Unbounded_String;
      Host    : Unbounded_String;
      Origin  : Unbounded_String;
   end record;

   function Trim_CR (Item : String) return String is
     (if Item'Length > 0 and then Item (Item'Last) = CR
      then Item (Item'First .. Item'Last - 1)
      else Item);

   function Suffix (Item : Unbounded_String; Count : Natural) return String is
     (if Length (Item) < Count then ""
      else Slice (Item, Length (Item) - Count + 1, Length (Item)));

   function Read_Request (Socket : GNAT.Sockets.Socket_Type) return Request is
      Buffer : Unbounded_String;
      Byte   : Ada.Streams.Stream_Element_Array (1 .. 1);
      Last   : Ada.Streams.Stream_Element_Offset;
   begin
      loop
         GNAT.Sockets.Receive_Socket (Socket, Byte, Last);
         if Last < Byte'First then
            raise Connection_Closed with "HTTP connection closed while reading";
         end if;
         Append (Buffer, Character'Val (Byte (1)));
         if Length (Buffer) > 16_384 then
            raise Protocol_Error with "HTTP headers are too large";
         end if;
         exit when Suffix (Buffer, 4) = Header_End
           or else Suffix (Buffer, 2) = Line_End;
      end loop;

      declare
         Text       : constant String := To_String (Buffer);
         First_End  : constant Natural := Ada.Strings.Fixed.Index (Text, LF_String);
         First_Space : Natural;
         Next_Space  : Natural;
         Pos        : Natural;
         Next       : Natural;
         Line       : Unbounded_String;
         Colon      : Natural;
         Name       : Unbounded_String;
         Value      : Unbounded_String;
         Result     : Request;
      begin
         if First_End = 0 then
            raise Protocol_Error with "malformed HTTP request line";
         end if;
         declare
            Request_Line : constant String :=
              Trim_CR (Text (Text'First .. First_End - 1));
         begin
            First_Space := Ada.Strings.Fixed.Index (Request_Line, " ");
            if First_Space = 0 then
               raise Protocol_Error with "malformed HTTP request line";
            end if;
            Next_Space := Ada.Strings.Fixed.Index
              (Request_Line, " ", First_Space + 1);
            if Next_Space = 0 then
               raise Protocol_Error with "malformed HTTP request line";
            end if;
            Result.Method := To_Unbounded_String
              (Request_Line (Request_Line'First .. First_Space - 1));
            Result.Path := To_Unbounded_String
              (Request_Line (First_Space + 1 .. Next_Space - 1));
         end;

         Pos := First_End + 1;
         while Pos <= Text'Last loop
            Next := Ada.Strings.Fixed.Index (Text, LF_String, Pos);
            if Next = 0 then
               Next := Text'Last + 1;
            end if;
            Line := To_Unbounded_String
              (Trim_CR (Text (Pos .. Next - 1)));
            exit when Length (Line) = 0;
            Colon := Ada.Strings.Fixed.Index (To_String (Line), ":");
            if Colon > 0 then
               Name := To_Unbounded_String
                 (Ada.Strings.Fixed.Translate
                    (Ada.Strings.Fixed.Trim
                       (Slice (Line, 1, Colon - 1), Ada.Strings.Both),
                     Ada.Strings.Maps.Constants.Lower_Case_Map));
               Value := To_Unbounded_String
                 (Ada.Strings.Fixed.Trim
                    (Slice (Line, Colon + 1, Length (Line)),
                     Ada.Strings.Both));
               if Name = "host" then
                  Result.Host := Value;
               elsif Name = "origin" then
                  Result.Origin := Value;
               elsif Name = "content-length"
                 and then To_String (Value) /= "0"
               then
                  raise Protocol_Error with "HTTP request bodies are not supported";
               elsif Name = "transfer-encoding" then
                  raise Protocol_Error with "chunked requests are not supported";
               end if;
            end if;
            Pos := Next + 1;
         end loop;
         return Result;
      end;
   end Read_Request;

   procedure Send_Response
     (Socket       : GNAT.Sockets.Socket_Type;
      Status       : String;
      Content_Type : String;
      Content      : String)
   is
      Header : constant String :=
        "HTTP/1.1 " & Status & CR & LF
        & "Content-Type: " & Content_Type & CR & LF
        & "Content-Length: " &
          Ada.Strings.Fixed.Trim
            (Integer'Image (Content'Length), Ada.Strings.Both) & CR & LF
        & "Cache-Control: no-store" & CR & LF
        & "X-Content-Type-Options: nosniff" & CR & LF
        & "Connection: close" & CR & LF & CR & LF;
   begin
      Write_All (Socket, Header);
      Write_All (Socket, Content);
   end Send_Response;

   procedure Write_Unbounded
     (Socket : GNAT.Sockets.Socket_Type;
      Item   : Unbounded_String)
   is
      Total    : constant Natural := Natural (Length (Item));
      Position : Positive := 1;
      Count    : Natural;
   begin
      while Position <= Total loop
         Count := Natural'Min (8192, Total - Position + 1);
         Write_All (Socket, Slice (Item, Position, Position + Count - 1));
         Position := Position + Count;
      end loop;
   end Write_Unbounded;

   procedure Send_Asset_Response
     (Socket       : GNAT.Sockets.Socket_Type;
      Status       : String;
      Content_Type : String;
      Content      : Unbounded_String)
   is
      Header : constant String :=
        "HTTP/1.1 " & Status & CR & LF
        & "Content-Type: " & Content_Type & CR & LF
        & "Content-Length: " &
          Ada.Strings.Fixed.Trim
            (Integer'Image (Natural (Length (Content))), Ada.Strings.Both)
          & CR & LF
        & "Cache-Control: no-store" & CR & LF
        & "X-Content-Type-Options: nosniff" & CR & LF
        & "Connection: close" & CR & LF & CR & LF;
   begin
      Write_All (Socket, Header);
      Write_Unbounded (Socket, Content);
   end Send_Asset_Response;

   procedure Send_SSE_Headers (Socket : GNAT.Sockets.Socket_Type) is
   begin
      Write_All
        (Socket,
         "HTTP/1.1 200 OK" & CR & LF
         & "Content-Type: text/event-stream" & CR & LF
         & "Cache-Control: no-cache" & CR & LF
         & "X-Content-Type-Options: nosniff" & CR & LF
         & "X-Accel-Buffering: no" & CR & LF
         & "Connection: keep-alive" & CR & LF & CR & LF);
   end Send_SSE_Headers;

   function Ends_With (Item : String; Suffix : String) return Boolean is
     (Item'Length >= Suffix'Length
      and then Item (Item'Last - Suffix'Length + 1 .. Item'Last) = Suffix);

   function Starts_With (Item : String; Prefix : String) return Boolean is
     (Item'Length >= Prefix'Length
      and then Item (Item'First .. Item'First + Prefix'Length - 1) = Prefix);

   function Read_Asset
     (Route        : String;
      Content_Type : out Unbounded_String) return Unbounded_String
   is
      Relative : constant String :=
        (if Route = "" or else Route = "index.html"
         then "html/boot.html" else Route);
      Path     : constant String := To_String (Asset_Root) & "/" & Relative;
      File     : Ada.Streams.Stream_IO.File_Type;
      Size     : Natural;
      Position : Natural;
      Count    : Natural;
      Result   : Unbounded_String;
   begin
      if Ada.Strings.Fixed.Index (Relative, "..") /= 0
        or else Ada.Strings.Fixed.Index (Relative, "\") /= 0
        or else Ada.Strings.Fixed.Index (Relative, "%") /= 0
      then
         raise Protocol_Error with "invalid asset path";
      end if;
      if not Ada.Directories.Exists (Path)
        or else Ada.Directories.Kind (Path) /= Ada.Directories.Ordinary_File
      then
         raise Ada.IO_Exceptions.Name_Error with "asset not found";
      end if;
      if Ada.Directories.Size (Path) > 32 * 1024 * 1024 then
         raise Protocol_Error with "asset is too large";
      end if;
      Size := Natural (Ada.Directories.Size (Path));

      Ada.Streams.Stream_IO.Open
        (File, Ada.Streams.Stream_IO.In_File, Path);
      Position := 1;
      while Position <= Size loop
         Count := Natural'Min (8192, Size - Position + 1);
         declare
            Bytes  : Ada.Streams.Stream_Element_Array
              (1 .. Ada.Streams.Stream_Element_Offset (Count));
            Text   : String (1 .. Count);
            Offset : Ada.Streams.Stream_Element_Offset := Bytes'First;
            Last   : Ada.Streams.Stream_Element_Offset;
         begin
            while Offset <= Bytes'Last loop
               Ada.Streams.Stream_IO.Read
                 (File, Bytes (Offset .. Bytes'Last), Last);
               if Last < Offset then
                  raise Ada.IO_Exceptions.End_Error with "truncated asset";
               end if;
               Offset := Last + 1;
            end loop;
            for I in Bytes'Range loop
               Text (Integer (I)) :=
                 Character'Val (Ada.Streams.Stream_Element'Pos (Bytes (I)));
            end loop;
            Append (Result, Text);
         end;
         Position := Position + Count;
      end loop;
      Ada.Streams.Stream_IO.Close (File);

      if Ends_With (Relative, ".html") then
         Content_Type := To_Unbounded_String ("text/html; charset=utf-8");
      elsif Ends_With (Relative, ".js") then
         Content_Type := To_Unbounded_String
           ("application/javascript; charset=utf-8");
      elsif Ends_With (Relative, ".css") then
         Content_Type := To_Unbounded_String ("text/css; charset=utf-8");
      elsif Ends_With (Relative, ".png") then
         Content_Type := To_Unbounded_String ("image/png");
      elsif Ends_With (Relative, ".gif") then
         Content_Type := To_Unbounded_String ("image/gif");
      elsif Ends_With (Relative, ".svg") then
         Content_Type := To_Unbounded_String ("image/svg+xml");
      else
         Content_Type := To_Unbounded_String ("application/octet-stream");
      end if;
      return Result;
   exception
      when others =>
         if Ada.Streams.Stream_IO.Is_Open (File) then
            Ada.Streams.Stream_IO.Close (File);
         end if;
         raise;
   end Read_Asset;

   function Authorized (Item : Request) return Boolean is
      Path         : constant String := To_String (Item.Path);
      Expected_Host : constant String :=
        "127.0.0.1:" &
        Ada.Strings.Fixed.Trim (Server_Port'Image, Ada.Strings.Both);
      Expected_Origin : constant String := "http://" & Expected_Host;
   begin
      if To_String (Item.Host) /= Expected_Host then
         return False;
      end if;
      if Length (Item.Origin) > 0
        and then To_String (Item.Origin) /= Expected_Origin
      then
         return False;
      end if;
      return Path'Length >= 66
        and then Path (1) = '/'
        and then Path (2 .. 65) = To_String (Session_Token)
        and then Path (66) = '/'
        and then Valid_Token (Path (2 .. 65));
   end Authorized;

   function Route (Item : Request) return String is
      Path : constant String := To_String (Item.Path);
   begin
      if Path'Length <= 66 then
         return "";
      end if;
      return Path (67 .. Path'Last);
   end Route;

   task type SSE_Task is
      entry Start
        (New_Socket     : GNAT.Sockets.Socket_Type;
         New_Generation : Positive);
   end SSE_Task;
   type SSE_Access is access SSE_Task;
   procedure Free_SSE is new Ada.Unchecked_Deallocation
     (Object => SSE_Task, Name => SSE_Access);
   Current_SSE : SSE_Access := null;

   task body SSE_Task is
      Socket     : GNAT.Sockets.Socket_Type;
      Generation : Positive;
      Sent       : Natural := 0;
   begin
      accept Start
        (New_Socket     : GNAT.Sockets.Socket_Type;
         New_Generation : Positive)
      do
         Socket := New_Socket;
         Generation := New_Generation;
      end Start;
      Send_SSE_Headers (Socket);
      Write_All (Socket, "retry: 500" & LF & LF);
      loop
         exit when not BBT_Dbg.Session.Is_Current (Generation);
         declare
            Items : constant BBT_Dbg.Session.Event_List :=
              BBT_Dbg.Session.Events_After (Sent, Generation);
         begin
            for Event of Items loop
               Write_All
                 (Socket,
                  "id: " &
                    Ada.Strings.Fixed.Trim (Event.Id'Image, Ada.Strings.Both)
                    & LF & "event: bbt" & LF & "data: " &
                    To_String (Event.Data) & LF & LF);
               Sent := Event.Id;
            end loop;
         end;
         Write_All (Socket, ":" & LF & LF);
         delay 0.25;
      end loop;
      Close_No_Error (Socket);
   exception
      when others =>
         BBT_Dbg.Session.Client_Closed (Generation);
         Close_No_Error (Socket);
         delay 2.0;
         BBT_Dbg.Session.Release_If_Closed (Generation);
   end SSE_Task;

   procedure Reap_SSE is
   begin
      if Current_SSE /= null then
         for I in 1 .. 100 loop
            exit when Current_SSE.all'Terminated;
            delay 0.005;
         end loop;
         if not Current_SSE.all'Terminated then
            abort Current_SSE.all;
         end if;
         for I in 1 .. 200 loop
            exit when Current_SSE.all'Terminated;
            delay 0.005;
         end loop;
         if not Current_SSE.all'Terminated then
            raise Program_Error with "previous SSE client did not stop";
         end if;
         Free_SSE (Current_SSE);
      end if;
   end Reap_SSE;

   procedure Start_SSE
     (Socket     : GNAT.Sockets.Socket_Type;
      Generation : Positive)
   is
   begin
      Reap_SSE;
      Current_SSE := new SSE_Task;
      Current_SSE.Start (Socket, Generation);
   end Start_SSE;

   procedure Handle_Command
     (Socket : GNAT.Sockets.Socket_Type;
      Name   : String)
   is
      Item : BBT.Control_Protocol.Frames.Frame;
      Status_Text : Unbounded_String;
   begin
      if Name = "command/step" then
         BBT.Control_Protocol.Messages.Encode_Continue (Item, Next_Step);
         Status_Text := To_Unbounded_String ("running to next stop");
      elsif Name = "command/scenario" then
         BBT.Control_Protocol.Messages.Encode_Continue (Item, Next_Scenario);
         Status_Text := To_Unbounded_String ("running to next scenario");
      elsif Name = "command/feature" then
         BBT.Control_Protocol.Messages.Encode_Continue (Item, Next_Feature);
         Status_Text := To_Unbounded_String ("running to next feature");
      elsif Name = "command/file" then
         BBT.Control_Protocol.Messages.Encode_Continue (Item, Next_File);
         Status_Text := To_Unbounded_String ("running to next file");
      elsif Name = "command/finish" then
         BBT.Control_Protocol.Messages.Encode_Empty (Item, Finish_Msg);
         Status_Text := To_Unbounded_String
           ("running to the end, no more stops");
      elsif Name = "command/pause/on" then
         BBT.Control_Protocol.Messages.Encode_Pause (Item, True);
      elsif Name = "command/pause/off" then
         BBT.Control_Protocol.Messages.Encode_Pause (Item, False);
      elsif Name = "command/close" then
         BBT.Control_Protocol.Messages.Encode_Empty (Item, Close_Msg);
         Status_Text := To_Unbounded_String ("Session closed");
      else
         Send_Response (Socket, "404 Not Found", "text/plain", "not found");
         return;
      end if;

      begin
         BBT_Dbg.Session.Send_Command (Item, To_String (Status_Text));
         Send_Response (Socket, "204 No Content", "text/plain", "");
      exception
         when Connection_Closed =>
            Send_Response (Socket, "409 Conflict", "text/plain", "engine closed");
         when Protocol_Error =>
            Send_Response (Socket, "400 Bad Request", "text/plain", "bad command");
      end;
   end Handle_Command;

   function Process_Connection
     (Socket : GNAT.Sockets.Socket_Type) return Boolean
   is
      Item : Request;
      Name : Unbounded_String;
   begin
      begin
         Item := Read_Request (Socket);
      exception
         when Protocol_Error =>
            Send_Response (Socket, "400 Bad Request", "text/plain", "bad request");
            return True;
      end;

      if not Authorized (Item) then
         Send_Response (Socket, "403 Forbidden", "text/plain", "forbidden");
         return True;
      end if;
      Name := To_Unbounded_String (Route (Item));

      if Name = "events" then
         if To_String (Item.Method) /= "GET" then
            Send_Response (Socket, "405 Method Not Allowed", "text/plain", "GET required");
            return True;
         end if;
         declare
            Generation : Positive;
         begin
            GNAT.Sockets.Set_Socket_Option
              (Socket, GNAT.Sockets.Socket_Level,
               (Name => GNAT.Sockets.Receive_Timeout,
                Timeout => GNAT.Sockets.Forever));
            BBT_Dbg.Session.Open_Client (Socket, Generation);
            Start_SSE (Socket, Generation);
         end;
         return False;
      end if;

      if Starts_With (To_String (Name), "command/") then
         if To_String (Item.Method) /= "POST" then
            Send_Response (Socket, "405 Method Not Allowed", "text/plain", "POST required");
         else
            Handle_Command (Socket, To_String (Name));
         end if;
         return True;
      end if;

      if To_String (Item.Method) /= "GET" then
         Send_Response (Socket, "405 Method Not Allowed", "text/plain", "GET required");
         return True;
      end if;

      if Name = "" or else Name = "index.html"
        or else Starts_With (To_String (Name), "js/")
        or else Starts_With (To_String (Name), "css/")
        or else Starts_With (To_String (Name), "html/")
      then
         begin
            declare
               Content_Type : Unbounded_String;
               Content         : constant Unbounded_String :=
                 Read_Asset (To_String (Name), Content_Type);
            begin
               Send_Asset_Response
                 (Socket, "200 OK", To_String (Content_Type), Content);
            end;
         exception
            when Ada.IO_Exceptions.Name_Error =>
               Send_Response (Socket, "404 Not Found", "text/plain", "not found");
            when Protocol_Error =>
               Send_Response (Socket, "403 Forbidden", "text/plain", "forbidden");
         end;
      else
         Send_Response (Socket, "404 Not Found", "text/plain", "not found");
      end if;
      return True;
   end Process_Connection;

   task type HTTP_Server_Task is
      entry Start
        (Listener : GNAT.Sockets.Socket_Type;
         Token    : String;
         Port     : Natural);
   end HTTP_Server_Task;

   Server : HTTP_Server_Task;

   task body HTTP_Server_Task is
   begin
      accept Start (Listener : GNAT.Sockets.Socket_Type;
                    Token    : String;
                    Port     : Natural)
      do
         Server_Listener := Listener;
         Session_Token := To_Unbounded_String (Token);
         Server_Port := Port;
         Asset_Root := Select_Asset_Root;
      end Start;

      loop
         declare
            Socket     : GNAT.Sockets.Socket_Type;
            Address    : GNAT.Sockets.Sock_Addr_Type;
            Close_After : Boolean;
         begin
            GNAT.Sockets.Accept_Socket (Server_Listener, Socket, Address);
            Current_Socket := Socket;
            begin
               GNAT.Sockets.Set_Socket_Option
                 (Socket, GNAT.Sockets.Socket_Level,
                  (Name => GNAT.Sockets.Receive_Timeout, Timeout => 5.0));
               Close_After := Process_Connection (Socket);
            exception
               when E : others =>
                  Ada.Text_IO.Put_Line
                    (Ada.Text_IO.Standard_Error,
                     "bbt_dbg HTTP: " & Ada.Exceptions.Exception_Name (E) & " : "
                     & Ada.Exceptions.Exception_Message (E) & ASCII.LF
                     & GNAT.Traceback.Symbolic.Symbolic_Traceback (E));
                  begin
                     Send_Response
                       (Socket, "500 Internal Server Error",
                        "text/plain", "internal error");
                  exception
                     when others => null;
                  end;
                  Close_After := True;
            end;
            Current_Socket := GNAT.Sockets.No_Socket;
            if Close_After then
               Close_No_Error (Socket);
            end if;
         exception
            when GNAT.Sockets.Socket_Error =>
               exit;
         end;
      end loop;
   exception
      when GNAT.Sockets.Socket_Error => null;
   end HTTP_Server_Task;

   procedure Start
     (Listener : GNAT.Sockets.Socket_Type;
      Token    : String;
      Port     : Natural)
   is
   begin
      Server.Start (Listener, Token, Port);
   end Start;

   procedure Shutdown is
   begin
      BBT_Dbg.Session.Shutdown;
      Close_No_Error (Current_Socket);
      Close_No_Error (Server_Listener);
      Current_Socket := GNAT.Sockets.No_Socket;
      Server_Listener := GNAT.Sockets.No_Socket;
      Reap_SSE;
   end Shutdown;

end BBT_Dbg.HTTP;
