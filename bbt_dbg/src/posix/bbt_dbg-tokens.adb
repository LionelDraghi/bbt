--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.IO_Exceptions;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with BBT.Control_Protocol;

package body BBT_Dbg.Tokens is

   use type Ada.Streams.Stream_Element_Offset;

   function Generate_Token return String is
      File   : Ada.Streams.Stream_IO.File_Type;
      Bytes  : Ada.Streams.Stream_Element_Array (1 .. 32);
      Offset : Ada.Streams.Stream_Element_Offset := Bytes'First;
      Last   : Ada.Streams.Stream_Element_Offset;
   begin
      Ada.Streams.Stream_IO.Open
        (File, Ada.Streams.Stream_IO.In_File, "/dev/urandom");
      while Offset <= Bytes'Last loop
         Ada.Streams.Stream_IO.Read
           (File, Bytes (Offset .. Bytes'Last), Last);
         if Last < Offset then
            raise Ada.IO_Exceptions.End_Error with "/dev/urandom is empty";
         end if;
         Offset := Last + 1;
      end loop;
      Ada.Streams.Stream_IO.Close (File);
      return BBT.Control_Protocol.To_Hex (Bytes);
   exception
      when others =>
         if Ada.Streams.Stream_IO.Is_Open (File) then
            Ada.Streams.Stream_IO.Close (File);
         end if;
         raise;
   end Generate_Token;

end BBT_Dbg.Tokens;
