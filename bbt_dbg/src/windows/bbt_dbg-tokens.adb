--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.Streams;
with BBT.Control_Protocol;
with Interfaces.C;
with System;

package body BBT_Dbg.Tokens is

   use type Interfaces.C.long;

   function BCryptGenRandom
     (Algorithm : System.Address;
      Buffer    : access Ada.Streams.Stream_Element;
      Length    : Interfaces.C.unsigned_long;
      Flags     : Interfaces.C.unsigned_long)
     return Interfaces.C.long
     with Import => True,
          Convention => Stdcall,
          External_Name => "BCryptGenRandom";

   pragma Linker_Options ("-lbcrypt");

   function Generate_Token return String is
      Bytes  : aliased Ada.Streams.Stream_Element_Array (1 .. 32);
      Status : Interfaces.C.long;
   begin
      Status := BCryptGenRandom
        (Algorithm => System.Null_Address,
         Buffer    => Bytes (1)'Access,
         Length    => Interfaces.C.unsigned_long (Bytes'Length),
         Flags     => 16#0000_0002#);
      if Status /= 0 then
         raise Program_Error with
           "BCryptGenRandom failed with status" & Status'Image;
      end if;
      return BBT.Control_Protocol.To_Hex (Bytes);
   end Generate_Token;

end BBT_Dbg.Tokens;
