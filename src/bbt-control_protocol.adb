--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

package body BBT.Control_Protocol is

   function Valid_Token (Token : String) return Boolean is
   begin
      if Token'Length /= Token_Length then
         return False;
      end if;

      for C of Token loop
         if C not in '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' then
            return False;
         end if;
      end loop;
      return True;
   end Valid_Token;

   function To_Hex (Bytes : Ada.Streams.Stream_Element_Array) return String is
      Hex_Digits : constant String := "0123456789abcdef";
      Result : String (1 .. Bytes'Length * 2);
      Pos    : Positive := 1;
   begin
      for B of Bytes loop
         Result (Pos) := Hex_Digits (Natural (B) / 16 + 1);
         Result (Pos + 1) := Hex_Digits (Natural (B) mod 16 + 1);
         Pos := Pos + 2;
      end loop;
      return Result;
   end To_Hex;

end BBT.Control_Protocol;
