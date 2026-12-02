-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-- -----------------------------------------------------------------------------

with Ada.Directories;
with Ada.Text_IO;

with Ada.Strings.Unbounded;

with Mixer_Model;

package body Mixer_Store is

   use Ada.Text_IO;
   use Mixer_Model;

   procedure Load is
      File : File_Type;
      Line : String (1 .. 256);
      Len  : Natural;
   begin
      if not Ada.Directories.Exists (State_File_Name) then
         return;
      end if;

      Open (File, In_File, State_File_Name);
      while not End_Of_File (File) loop
         Get_Line (File, Line, Len);
         if Len > 2 then
            if Line (1 .. 2) = "C " then
               if Line (3 .. Len)'Length > 4
                 and then Line (3 .. 6) = "Bass"
               then
                  Set_Level (Bass, Level_Range'Value (Line (8 .. Len)));
               elsif Line (3 .. Len)'Length > 6
                 and then Line (3 .. 8) = "Treble"
               then
                  Set_Level (Treble, Level_Range'Value (Line (10 .. Len)));
               end if;
            elsif Line (1 .. 2) = "M " then
               if Line (3 .. Len) = "Bass" then
                  Set_Muted (Bass, True);
               elsif Line (3 .. Len) = "Treble" then
                  Set_Muted (Treble, True);
               end if;
            elsif Line (1 .. 2) = "S " then
               Set_Solo (Line (3 .. Len));
            end if;
         end if;
      end loop;
      Close (File);
   exception
      when Name_Error | Use_Error =>
         --  unreadable state file: a fresh app
         if Is_Open (File) then
            Close (File);
         end if;
   end Load;

   procedure Save is
      File : File_Type;
   begin
      Create (File, Out_File, State_File_Name);
      for C in Channel_Kind loop
         Put_Line (File, "C " & Channel_Name (C) & " " & Image (Levels (C)));
         --  A muted channel is the one that carries a line: the absent
         --  line is the unmuted channel, as the format reads it
         if Muted_Of (C) then
            Put_Line (File, "M " & Channel_Name (C));
         end if;
      end loop;
      Put_Line (File, "S " & Ada.Strings.Unbounded.To_String (Solo_Option));
      Close (File);
   exception
      when others =>
         if Is_Open (File) then
            Close (File);
         end if;
         raise;
   end Save;

end Mixer_Store;
