--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.Streams;

package body BBT.Control_Protocol.Frames is
   use Ada.Streams;

   Header_Length : constant Stream_Element_Offset := 16;

   function To_Bytes (Item : String) return Stream_Element_Array is
      Result : Stream_Element_Array (1 .. Item'Length);
   begin
      for I in Item'Range loop
         Result (Stream_Element_Offset (I)) :=
           Stream_Element (Character'Pos (Item (I)));
      end loop;
      return Result;
   end To_Bytes;

   function To_String (Item : Stream_Element_Array) return String is
      Result : String (1 .. Item'Length);
   begin
      for I in Item'Range loop
         Result (Integer (I)) := Character'Val (Stream_Element'Pos (Item (I)));
      end loop;
      return Result;
   end To_String;

   procedure Read_Exact
     (Socket : GNAT.Sockets.Socket_Type;
      Buffer : in out Stream_Element_Array)
   is
      Offset : Stream_Element_Offset := Buffer'First;
      Last   : Stream_Element_Offset;
   begin
      while Offset <= Buffer'Last loop
         GNAT.Sockets.Receive_Socket
           (Socket, Buffer (Offset .. Buffer'Last), Last);
         if Last < Offset then
            raise Connection_Closed with "connection closed while reading";
         end if;
         Offset := Last + 1;
      end loop;
   end Read_Exact;

   procedure Write_All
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
            raise Connection_Closed with "connection closed while writing";
         end if;
         Offset := Last + 1;
      end loop;
   end Write_All;

   procedure Put_U16_At
     (Buffer : in out Stream_Element_Array;
      Index  : Stream_Element_Offset;
      Value  : U16)
   is
   begin
      Buffer (Index) := Stream_Element (Shift_Right (Value, 8));
      Buffer (Index + 1) := Stream_Element (Value and 16#ff#);
   end Put_U16_At;

   procedure Put_U64_At
     (Buffer : in out Stream_Element_Array;
      Index  : Stream_Element_Offset;
      Value  : U64)
   is
   begin
      for I in 0 .. 7 loop
         Buffer (Index + Stream_Element_Offset (I)) :=
           Stream_Element (Shift_Right (Value, 56 - 8 * I) and 16#ff#);
      end loop;
   end Put_U64_At;

   function Get_U16_At
     (Buffer : Stream_Element_Array;
      Index  : Stream_Element_Offset) return U16
   is
   begin
      return U16 (Shift_Left (U16 (Buffer (Index)), 8))
        or U16 (Buffer (Index + 1));
   end Get_U16_At;

   function Get_U64_At
     (Buffer : Stream_Element_Array;
      Index  : Stream_Element_Offset) return U64
   is
      Result : U64 := 0;
   begin
      for I in 0 .. 7 loop
         Result := Shift_Left (Result, 8)
           or U64 (Buffer (Index + Stream_Element_Offset (I)));
      end loop;
      return Result;
   end Get_U64_At;

   function Kind_From_Code (Code : U16) return Message_Kind is
   begin
      case Code is
         when 1 => return Handshake_Msg;
         when 2 => return Handshake_Ack_Msg;
         when 3 => return Source_Msg;
         when 4 => return Event_Msg;
         when 5 => return Output_Msg;
         when 6 => return Continue_Msg;
         when 7 => return Finish_Msg;
         when 8 => return Pause_On_Error_Msg;
         when 9 => return Close_Msg;
         when 10 => return Error_Msg;
         when 11 => return Model_Msg;
         when others =>
            raise Protocol_Error with "unknown message kind" & U16'Image (Code);
      end case;
   end Kind_From_Code;

   function Code_Of (Kind : Message_Kind) return U16 is
   begin
      case Kind is
         when Handshake_Msg => return 1;
         when Handshake_Ack_Msg => return 2;
         when Source_Msg => return 3;
         when Event_Msg => return 4;
         when Output_Msg => return 5;
         when Continue_Msg => return 6;
         when Finish_Msg => return 7;
         when Pause_On_Error_Msg => return 8;
         when Close_Msg => return 9;
         when Error_Msg => return 10;
         when Model_Msg => return 11;
      end case;
   end Code_Of;

   procedure Send_Frame
     (Socket : GNAT.Sockets.Socket_Type;
      Item   : Frame)
   is
      Text   : constant String := Ada.Strings.Unbounded.To_String (Item.Payload);
      Header : Stream_Element_Array (1 .. Header_Length);
   begin
      if Item.Header.Version /= Protocol_Version then
         raise Protocol_Error with "unsupported protocol version";
      end if;
      if Item.Header.Payload_Length /= U64 (Text'Length)
        or else Item.Header.Payload_Length > Max_Payload_Length
      then
         raise Protocol_Error with "invalid payload length";
      end if;

      Header (1 .. 4) := To_Bytes ("BBTC");
      Put_U16_At (Header, 5, Item.Header.Version);
      Put_U16_At (Header, 7, Code_Of (Item.Header.Kind));
      Put_U64_At (Header, 9, Item.Header.Payload_Length);
      Write_All (Socket, Header);
      Write_All (Socket, To_Bytes (Text));
   end Send_Frame;

   procedure Receive_Frame
     (Socket : GNAT.Sockets.Socket_Type;
      Item   : out Frame)
   is
      Header : Stream_Element_Array (1 .. Header_Length);
      Length : U64;
   begin
      Read_Exact (Socket, Header);
      if Header (1 .. 4) /= To_Bytes ("BBTC") then
         raise Protocol_Error with "invalid frame magic";
      end if;

      Item.Header.Version := Get_U16_At (Header, 5);
      if Item.Header.Version /= Protocol_Version then
         raise Protocol_Error with
           "unsupported protocol version" & U16'Image (Item.Header.Version);
      end if;
      Item.Header.Kind := Kind_From_Code (Get_U16_At (Header, 7));
      Length := Get_U64_At (Header, 9);
      if Length > Max_Payload_Length
        or else Length > U64 (Stream_Element_Offset'Last)
      then
         raise Protocol_Error with "frame payload is too large";
      end if;
      Item.Header.Payload_Length := Length;

      declare
         Bytes : Stream_Element_Array (1 .. Stream_Element_Offset (Length));
      begin
         Read_Exact (Socket, Bytes);
         Item.Payload := Ada.Strings.Unbounded.To_Unbounded_String
           (To_String (Bytes));
      end;
   end Receive_Frame;

   procedure Check_Additional (W : Field_Writer; Additional : U64) is
   begin
      if Additional > Max_Payload_Length
        or else U64 (Ada.Strings.Unbounded.Length (W.Buffer)) + Additional
               > Max_Payload_Length
      then
         raise Protocol_Error with "payload is too large";
      end if;
   end Check_Additional;

   procedure Initialize (W : out Field_Writer) is
   begin
      W.Buffer := Ada.Strings.Unbounded.Null_Unbounded_String;
   end Initialize;

   procedure Put_U16 (W : in out Field_Writer; Value : U16) is
      Bytes : Stream_Element_Array (1 .. 2);
   begin
      Put_U16_At (Bytes, 1, Value);
      Check_Additional (W, 2);
      Ada.Strings.Unbounded.Append (W.Buffer, To_String (Bytes));
   end Put_U16;

   procedure Put_U64 (W : in out Field_Writer; Value : U64) is
      Bytes : Stream_Element_Array (1 .. 8);
   begin
      Put_U64_At (Bytes, 1, Value);
      Check_Additional (W, 8);
      Ada.Strings.Unbounded.Append (W.Buffer, To_String (Bytes));
   end Put_U64;

   procedure Put_Bool (W : in out Field_Writer; Value : Boolean) is
   begin
      Check_Additional (W, 1);
      Ada.Strings.Unbounded.Append
        (W.Buffer, [1 => (if Value then Character'Val (1)
                          else Character'Val (0))]);
   end Put_Bool;

   procedure Put_Field (W : in out Field_Writer; Value : String) is
   begin
      Check_Additional (W, U64 (Value'Length) + 8);
      Put_U64 (W, U64 (Value'Length));
      Ada.Strings.Unbounded.Append (W.Buffer, Value);
   end Put_Field;

   function Payload (W : Field_Writer) return String is
     (Ada.Strings.Unbounded.To_String (W.Buffer));

   procedure Initialize (R : out Field_Reader; Payload : String) is
   begin
      R.Buffer := Ada.Strings.Unbounded.To_Unbounded_String (Payload);
      R.Position := 1;
   end Initialize;

   function At_End (R : Field_Reader) return Boolean is
     (R.Position > Ada.Strings.Unbounded.Length (R.Buffer));

   function Remaining (R : Field_Reader) return Natural is
     (if At_End (R) then 0
      else Ada.Strings.Unbounded.Length (R.Buffer) - R.Position + 1);

   function Read_Bytes (R : in out Field_Reader; Count : U64) return String is
      Text : constant String := Ada.Strings.Unbounded.To_String (R.Buffer);
      Len  : Natural;
   begin
      if Count > U64 (Remaining (R)) then
         raise Protocol_Error with "truncated payload field";
      end if;
      Len := Natural (Count);
      if Len = 0 then
         return "";
      end if;
      declare
         Result : constant String (1 .. Len) :=
           Text (R.Position .. R.Position + Len - 1);
      begin
         R.Position := R.Position + Len;
         return Result;
      end;
   end Read_Bytes;

   function Get_U16 (R : in out Field_Reader) return U16 is
      Text : constant String := Read_Bytes (R, 2);
   begin
      return Shift_Left (U16 (Character'Pos (Text (1))), 8)
        or U16 (Character'Pos (Text (2)));
   end Get_U16;

   function Get_U64 (R : in out Field_Reader) return U64 is
      Text   : constant String := Read_Bytes (R, 8);
      Result : U64 := 0;
   begin
      for C of Text loop
         Result := Shift_Left (Result, 8)
           or U64 (Character'Pos (C));
      end loop;
      return Result;
   end Get_U64;

   function Get_Bool (R : in out Field_Reader) return Boolean is
      Value : constant Natural := Character'Pos (Read_Bytes (R, 1) (1));
   begin
      case Value is
         when 0 => return False;
         when 1 => return True;
         when others => raise Protocol_Error with "invalid boolean value";
      end case;
   end Get_Bool;

   function Get_Field (R : in out Field_Reader) return String is
      Length : constant U64 := Get_U64 (R);
   begin
      if Length > Max_Payload_Length then
         raise Protocol_Error with "field is too large";
      end if;
      return Read_Bytes (R, Length);
   end Get_Field;

end BBT.Control_Protocol.Frames;
