--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.Command_Line;
with Ada.Containers;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with GNAT.Sockets;
with Interfaces;
with BBT.Control_Protocol;
with BBT.Control_Protocol.Frames;
with BBT.Control_Protocol.Messages;

procedure Test_Control_Protocol is
   use Ada.Containers;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Interfaces;
   use BBT.Control_Protocol;
   use BBT.Control_Protocol.Frames;
   use BBT.Control_Protocol.Messages;

   Failures : Natural := 0;
   Token : constant String :=
     "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";
   Binary : constant String :=
     "A" & Character'Val (0) & Character'Val (10)
     & Character'Val (255) & "Z";

   procedure Check (Condition : Boolean; Title : String) is
   begin
      if Condition then
         Ada.Text_IO.Put_Line ("ok - " & Title);
      else
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("not ok - " & Title);
      end if;
   end Check;

   function To_Bytes (Item : String) return Stream_Element_Array is
      Result : Stream_Element_Array (1 .. Item'Length);
   begin
      for I in Item'Range loop
         Result (Stream_Element_Offset (I)) :=
           Stream_Element (Character'Pos (Item (I)));
      end loop;
      return Result;
   end To_Bytes;

   procedure Send_All
     (Socket : GNAT.Sockets.Socket_Type;
      Buffer : Stream_Element_Array)
   is
      Offset : Stream_Element_Offset := Buffer'First;
      Last   : Stream_Element_Offset;
   begin
      while Offset <= Buffer'Last loop
         GNAT.Sockets.Send_Socket
           (Socket, Buffer (Offset .. Buffer'Last), Last);
         if Last < Offset then
            raise Program_Error with "test socket closed while writing";
         end if;
         Offset := Last + 1;
      end loop;
   end Send_All;

   procedure Set_U16
     (Buffer : in out Stream_Element_Array;
      Index  : Stream_Element_Offset;
      Value  : U16)
   is
   begin
      Buffer (Index) := Stream_Element (Value / 256);
      Buffer (Index + 1) := Stream_Element (Value mod 256);
   end Set_U16;

   procedure Set_U64
     (Buffer : in out Stream_Element_Array;
      Index  : Stream_Element_Offset;
      Value  : U64)
   is
   begin
      for I in 0 .. 7 loop
         Buffer (Index + Stream_Element_Offset (I)) :=
           Stream_Element (Value / (256 ** (7 - I)) mod 256);
      end loop;
   end Set_U64;

   function Make_Header
     (Magic   : String;
      Version : U16;
      Kind    : U16;
      Length  : U64) return Stream_Element_Array
   is
      Result : Stream_Element_Array (1 .. 16);
   begin
      Result (1 .. 4) := To_Bytes (Magic);
      Set_U16 (Result, 5, Version);
      Set_U16 (Result, 7, Kind);
      Set_U64 (Result, 9, Length);
      return Result;
   end Make_Header;

   function Roundtrip (Item : Frame) return Frame is
      Left, Right : GNAT.Sockets.Socket_Type;
      Result      : Frame;
   begin
      GNAT.Sockets.Create_Socket_Pair (Left, Right);
      Send_Frame (Left, Item);
      Receive_Frame (Right, Result);
      GNAT.Sockets.Close_Socket (Left);
      GNAT.Sockets.Close_Socket (Right);
      return Result;
   end Roundtrip;

   procedure Check_Empty (Kind : Message_Kind) is
      Item : Frame;
   begin
      Encode_Empty (Item, Kind);
      Decode_Empty (Roundtrip (Item), Kind);
      Check (True, "empty message " & Message_Kind'Image (Kind));
   end Check_Empty;

   procedure Check_Bad_Header
     (Title   : String;
      Magic   : String;
      Version : U16;
      Kind    : U16;
      Length  : U64)
   is
      Left, Right : GNAT.Sockets.Socket_Type;
      Header      : constant Stream_Element_Array :=
        Make_Header (Magic, Version, Kind, Length);
      Item        : Frame;
   begin
      GNAT.Sockets.Create_Socket_Pair (Left, Right);
      Send_All (Left, Header);
      begin
         Receive_Frame (Right, Item);
         Check (False, Title);
      exception
         when Protocol_Error =>
            Check (True, Title);
      end;
      GNAT.Sockets.Close_Socket (Left);
      GNAT.Sockets.Close_Socket (Right);
   end Check_Bad_Header;

   type Action is access procedure;

   procedure Expect_Error (Title : String; A : Action) is
   begin
      A.all;
      Check (False, Title);
   exception
      when Protocol_Error =>
         Check (True, Title);
   end Expect_Error;

   procedure Truncated_Field is
      W : Field_Writer;
      R : Field_Reader;
   begin
      Initialize (W);
      Put_U64 (W, 5);
      Initialize (R, Payload (W) & "ab");
      declare
         Unused : constant String := Get_Field (R);
         pragma Unreferenced (Unused);
      begin
         null;
      end;
   end Truncated_Field;

   procedure Invalid_Boolean is
      R : Field_Reader;
   begin
      Initialize (R, [1 => Character'Val (2)]);
      declare
         Unused : constant Boolean := Get_Bool (R);
         pragma Unreferenced (Unused);
      begin
         null;
      end;
   end Invalid_Boolean;

   procedure Wrong_Message_Kind is
      Item : Frame;
      Event : Event_Data;
   begin
      Encode_Output (Item, "output");
      Decode_Event (Item, Event);
   end Wrong_Message_Kind;

   procedure Trailing_Bytes is
      Item : Frame;
   begin
      Encode_Empty (Item, Finish_Msg);
      Append (Item.Payload, "x");
      Item.Header.Payload_Length := Item.Header.Payload_Length + 1;
      Decode_Empty (Item, Finish_Msg);
   end Trailing_Bytes;

   procedure Check_Fragmented_Frame is
      Left, Right : GNAT.Sockets.Socket_Type;
      W           : Field_Writer;
   begin
      GNAT.Sockets.Create_Socket_Pair (Left, Right);
      Initialize (W);
      Put_Field (W, Binary);
      declare
         Encoded : constant String := Payload (W);
         Header  : constant Stream_Element_Array :=
           Make_Header ("BBTC", Protocol_Version, 5, U64 (Encoded'Length));
         task Sender;
         task body Sender is
         begin
            Send_All (Left, Header (1 .. 5));
            delay 0.02;
            Send_All (Left, Header (6 .. 16));
            Send_All (Left, To_Bytes (Encoded));
         end Sender;
         Item : Frame;
         Text : Unbounded_String;
      begin
         Receive_Frame (Right, Item);
         Decode_Output (Item, Text);
         Check (To_String (Text) = Binary, "fragmented frame round trip");
      end;
      GNAT.Sockets.Close_Socket (Left);
      GNAT.Sockets.Close_Socket (Right);
   end Check_Fragmented_Frame;

   procedure Check_Connection_Closed is
      Left, Right : GNAT.Sockets.Socket_Type;
      Item        : Frame;
   begin
      GNAT.Sockets.Create_Socket_Pair (Left, Right);
      GNAT.Sockets.Close_Socket (Left);
      begin
         Receive_Frame (Right, Item);
         Check (False, "orderly connection close");
      exception
         when Connection_Closed =>
            Check (True, "orderly connection close");
      end;
      GNAT.Sockets.Close_Socket (Right);
   end Check_Connection_Closed;

   W : Field_Writer;
   R : Field_Reader;
   Item : Frame;
   Text : Unbounded_String;
   Source : Source_Data;
   Decoded_Source : Source_Data;
   Event : Event_Data;
   Decoded_Event : Event_Data;
   Model : Model_Data;
   Decoded_Model : Model_Data;
   Document : Document_Info;
   Feature : Feature_Info;
   To : Scope;
   On : Boolean;
begin
   Check (Valid_Token (Token), "valid token accepted");
   Check (not Valid_Token ("abc"), "short token rejected");
   Check (not Valid_Token ([1 .. 64 => 'g']), "non hex token rejected");
   Check (To_Hex (To_Bytes
     ([1 => Character'Val (0), 2 => Character'Val (15),
      3 => Character'Val (16), 4 => Character'Val (255)])) = "000f10ff",
     "hex encoding");

   Initialize (W);
   Put_U16 (W, 16#1234#);
   Put_U64 (W, 16#0102030405060708#);
   Put_Bool (W, True);
   Put_Field (W, Binary);
   Initialize (R, Payload (W));
   Check (Get_U16 (R) = 16#1234#, "field u16 round trip");
   Check (Get_U64 (R) = 16#0102030405060708#, "field u64 round trip");
   Check (Get_Bool (R), "field boolean round trip");
   Check (Get_Field (R) = Binary, "binary field round trip");
   Check (At_End (R), "field reader consumes exact payload");

   Encode_Handshake (Item, Token);
   Decode_Handshake (Roundtrip (Item), Text);
   Check (To_String (Text) = Token, "handshake round trip");

   Source.File_Name := To_Unbounded_String ("scenario.md");
   Source.Lines.Append (To_Unbounded_String (""));
   Source.Lines.Append (To_Unbounded_String (Binary));
   Source.Lines.Append (To_Unbounded_String ("last"));
   Encode_Source (Item, Source);
   Decode_Source (Roundtrip (Item), Decoded_Source);
   Check (Decoded_Source.File_Name = Source.File_Name
          and then Decoded_Source.Lines.Length = 3
          and then Decoded_Source.Lines (2) = Source.Lines (2),
          "source round trip with empty and binary lines");

   Event.Kind := Before_Step;
   Event.Location.File := To_Unbounded_String ("scenario.md");
   Event.Location.Line := 12;
   Event.Location.Column := 4;
   Event.Failed := True;
   Event.Label := To_Unbounded_String ("step label");
   Event.Feature := To_Unbounded_String ("feature label");
   Event.Is_Background := True;
   Encode_Event (Item, Event);
   Decode_Event (Roundtrip (Item), Decoded_Event);
   Check (Decoded_Event.Kind = Event.Kind
          and then Decoded_Event.Location.File = Event.Location.File
          and then Decoded_Event.Location.Line = 12
          and then Decoded_Event.Location.Column = 4
          and then Decoded_Event.Failed
          and then Decoded_Event.Label = Event.Label
          and then Decoded_Event.Feature = Event.Feature
          and then Decoded_Event.Is_Background,
          "event round trip");

   Encode_Output (Item, Binary);
   Decode_Output (Roundtrip (Item), Text);
   Check (To_String (Text) = Binary, "output round trip");

   for S in Scope loop
      Encode_Continue (Item, S);
      Decode_Continue (Roundtrip (Item), To);
      Check (To = S, "continue scope " & Scope'Image (S));
   end loop;

   for K in Handshake_Ack_Msg .. Handshake_Ack_Msg loop
      Check_Empty (K);
   end loop;
   Check_Empty (Finish_Msg);
   Check_Empty (Close_Msg);

   for B in Boolean loop
      Encode_Pause (Item, B);
      Decode_Pause (Roundtrip (Item), On);
      Check (On = B, "pause flag " & Boolean'Image (B));
   end loop;

   Encode_Error (Item, "failure");
   Decode_Error (Roundtrip (Item), Text);
   Check (To_String (Text) = "failure", "error message round trip");

   Model.Total_Steps := 42;
   Document.Name := To_Unbounded_String ("doc.md");
   Document.Line := 1;
   Document.Direct_Scenarios.Append
     (Scenario_Info'(Name => To_Unbounded_String ("direct"), Line => 3));
   Feature.Name := To_Unbounded_String ("feature");
   Feature.Line := 5;
   Feature.Scenarios.Append
     (Scenario_Info'(Name => To_Unbounded_String ("nested"), Line => 7));
   Document.Features.Append (Feature);
   Model.Documents.Append (Document);
   Encode_Model (Item, Model);
   Decode_Model (Roundtrip (Item), Decoded_Model);
   Check (Decoded_Model.Total_Steps = 42
          and then Decoded_Model.Documents.Length = 1
          and then Decoded_Model.Documents (1).Direct_Scenarios.Length = 1
          and then Decoded_Model.Documents (1).Features.Length = 1
          and then Decoded_Model.Documents (1).Features (1).Scenarios (1).Line
                  = 7,
          "nested model round trip");

   Expect_Error ("truncated field rejected", Truncated_Field'Access);
   Expect_Error ("invalid boolean rejected", Invalid_Boolean'Access);
   Expect_Error ("wrong message kind rejected", Wrong_Message_Kind'Access);
   Expect_Error ("trailing bytes rejected", Trailing_Bytes'Access);

   Check_Bad_Header ("bad magic rejected", "NOPE", 1, 1, 0);
   Check_Bad_Header ("bad version rejected", "BBTC", 2, 1, 0);
   Check_Bad_Header ("bad kind rejected", "BBTC", 1, 99, 0);
   Check_Bad_Header ("oversize frame rejected", "BBTC", 1, 1,
                     Max_Payload_Length + 1);

   Check_Fragmented_Frame;
   Check_Connection_Closed;

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("control protocol tests: PASS");
   else
      Ada.Text_IO.Put_Line ("control protocol tests: FAIL");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Control_Protocol;
