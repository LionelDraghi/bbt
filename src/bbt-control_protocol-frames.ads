--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.Strings.Unbounded;
with GNAT.Sockets;

package BBT.Control_Protocol.Frames is

   type Frame_Header is record
      Version        : U16 := Protocol_Version;
      Kind           : Message_Kind := Handshake_Msg;
      Payload_Length : U64 := 0;
   end record;

   type Frame is record
      Header  : Frame_Header := (others => <>);
      Payload : Ada.Strings.Unbounded.Unbounded_String :=
        Ada.Strings.Unbounded.Null_Unbounded_String;
   end record;

   procedure Send_Frame
     (Socket : GNAT.Sockets.Socket_Type;
      Item   : Frame);

   procedure Receive_Frame
     (Socket : GNAT.Sockets.Socket_Type;
      Item   : out Frame);

   type Field_Writer is private;
   procedure Initialize (W : out Field_Writer);
   procedure Put_U16 (W : in out Field_Writer; Value : U16);
   procedure Put_U64 (W : in out Field_Writer; Value : U64);
   procedure Put_Bool (W : in out Field_Writer; Value : Boolean);
   procedure Put_Field (W : in out Field_Writer; Value : String);
   function Payload (W : Field_Writer) return String;

   type Field_Reader is private;
   procedure Initialize (R : out Field_Reader; Payload : String);
   function Get_U16 (R : in out Field_Reader) return U16;
   function Get_U64 (R : in out Field_Reader) return U64;
   function Get_Bool (R : in out Field_Reader) return Boolean;
   function Get_Field (R : in out Field_Reader) return String;
   function At_End (R : Field_Reader) return Boolean;
   function Remaining (R : Field_Reader) return Natural;

private

   type Field_Writer is record
      Buffer : Ada.Strings.Unbounded.Unbounded_String;
   end record;

   type Field_Reader is record
      Buffer   : Ada.Strings.Unbounded.Unbounded_String;
      Position : Positive := 1;
   end record;

end BBT.Control_Protocol.Frames;
