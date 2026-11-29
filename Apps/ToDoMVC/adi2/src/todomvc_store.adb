-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-- -----------------------------------------------------------------------------

with Ada.Directories;
with Ada.Text_IO;

with Ada.Strings.Unbounded;

package body TodoMVC_Store is

   use Ada.Text_IO;
   use TodoMVC_Model;

   procedure Load (List : in out Todo_List) is
      File : File_Type;
      Line : String (1 .. 1024);
      Len  : Natural;
   begin
      if not Ada.Directories.Exists (State_File_Name) then
         return;
      end if;

      Open (File, In_File, State_File_Name);
      while not End_Of_File (File) loop
         Get_Line (File, Line, Len);
         if Len > 2 then
            if Line (1 .. 2) = "S " then
               Set_Show_Done_List (List, Line (3 .. Len) = "on");
            elsif Line (1 .. 2) = "U " or else Line (1 .. 2) = "D " then
               declare
                  Added : constant Boolean := Add (List, Line (3 .. Len));
               begin
                  if Added then
                     Set_Done (List, Length (List), Line (1) = 'D');
                  end if;
               end;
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

   procedure Save (List : Todo_List) is
      File : File_Type;
   begin
      --  The display state of the Done zone is persisted like the
      --  todos: an application restarted with the zone collapsed
      --  starts collapsed, so the file exists even with no todo.
      Create (File, Out_File, State_File_Name);
      Put_Line (File, "S " & (if Show_Done_List (List) then "on" else "off"));
      for I in 1 .. Length (List) loop
         declare
            Item : constant Todo := Todo_At (List, I);
         begin
            Put_Line
              (File,
               (if Item.Done then "D " else "U ")
               & Ada.Strings.Unbounded.To_String (Item.Title));
         end;
      end loop;
      Close (File);
   end Save;

end TodoMVC_Store;
