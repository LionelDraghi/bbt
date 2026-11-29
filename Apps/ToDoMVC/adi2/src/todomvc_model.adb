-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-- -----------------------------------------------------------------------------

with Ada.Strings.Fixed;

package body TodoMVC_Model is

   use Todo_Vectors;

   function Trimmed (Text : String) return String is
     (Ada.Strings.Fixed.Trim (Text, Ada.Strings.Both));

   function Image (Value : Natural) return String is
     (Ada.Strings.Fixed.Trim (Natural'Image (Value), Ada.Strings.Left));

   function Length (List : Todo_List) return Natural is
     (Natural (List.Todos.Length));

   function Todo_At (List : Todo_List; Index : Positive) return Todo is
   begin
      if Index > Length (List) then
         return (Title => Null_Unbounded_String, Done => False);
      end if;
      return List.Todos.Element (Index);
   end Todo_At;

   function Active_Count (List : Todo_List) return Natural is
      Count : Natural := 0;
   begin
      for I in 1 .. Length (List) loop
         if not List.Todos.Element (I).Done then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Active_Count;

   function Counter_Text (List : Todo_List) return String is
      Active : constant Natural := Active_Count (List);
   begin
      if Active = 1 then
         return "1 item left";
      end if;
      return Image (Active) & " items left";
   end Counter_Text;

   function Show_Done_List (List : Todo_List) return Boolean is
     (List.Show_Done);

   function Duplicate
     (List : Todo_List; Title : String; Ignored : Natural := 0) return Boolean
   is
      Text : constant String := Trimmed (Title);
   begin
      for I in 1 .. Length (List) loop
         if I /= Ignored
           and then Ada.Strings.Unbounded.To_String (List.Todos.Element (I).Title)
                    = Text
         then
            return True;
         end if;
      end loop;
      return False;
   end Duplicate;

   function Add (List : in out Todo_List; Title : String) return Boolean is
      Text : constant String := Trimmed (Title);
   begin
      if Text'Length = 0 or else Duplicate (List, Text) then
         return False;
      end if;
      List.Todos.Append
        (Todo'(Title => To_Unbounded_String (Text), Done => False));
      return True;
   end Add;

   procedure Delete (List : in out Todo_List; Index : Positive) is
   begin
      if Index <= Length (List) then
         List.Todos.Delete (Index);
      end if;
   end Delete;

   function Delete_And_Succeed
     (List : in out Todo_List; Index : Positive) return Natural
   is
      Done : constant Boolean :=
        Index <= Length (List) and then List.Todos.Element (Index).Done;
   begin
      if Index > Length (List) then
         return 0;
      end if;
      Delete (List, Index);
      --  The freed slot holds what followed the deleted todo, and the
      --  selection only moves to a todo of the same list: it clears
      --  when nothing of that list follows
      if Index <= Length (List) and then List.Todos.Element (Index).Done = Done
      then
         return Index;
      end if;
      return 0;
   end Delete_And_Succeed;

   procedure Set_Done
     (List : in out Todo_List; Index : Positive; Done : Boolean) is
   begin
      if Index <= Length (List) then
         declare
            Item : Todo := List.Todos.Element (Index);
         begin
            Item.Done := Done;
            List.Todos.Replace_Element (Index, Item);
         end;
      end if;
   end Set_Done;

   procedure Toggle (List : in out Todo_List; Index : Positive) is
   begin
      if Index <= Length (List) then
         Set_Done (List, Index, not List.Todos.Element (Index).Done);
      end if;
   end Toggle;

   function Rename
     (List : in out Todo_List; Index : Positive; Title : String)
      return Boolean
   is
      Text : constant String := Trimmed (Title);
   begin
      if Index > Length (List) then
         return False;
      end if;
      if Text'Length = 0 then
         --  Committed empty: the todo goes
         Delete (List, Index);
         return True;
      end if;
      if Duplicate (List, Text, Ignored => Index) then
         return False;
      end if;
      declare
         Item : Todo := List.Todos.Element (Index);
      begin
         Item.Title := To_Unbounded_String (Text);
         List.Todos.Replace_Element (Index, Item);
      end;
      return True;
   end Rename;

   procedure Clear_Completed (List : in out Todo_List) is
   begin
      for I in reverse 1 .. Length (List) loop
         if List.Todos.Element (I).Done then
            Delete (List, I);
         end if;
      end loop;
   end Clear_Completed;

   procedure Set_Show_Done_List (List : in out Todo_List; Value : Boolean) is
   begin
      List.Show_Done := Value;
   end Set_Show_Done_List;

   procedure Clear (List : in out Todo_List) is
   begin
      List.Todos.Clear;
      List.Show_Done := True;
   end Clear;

end TodoMVC_Model;
