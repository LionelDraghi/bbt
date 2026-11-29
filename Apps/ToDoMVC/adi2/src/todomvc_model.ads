-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-- -----------------------------------------------------------------------------

--  The ToDoMVC model of the Adi2 witness: the todos in creation order,
--  their completed state, and the display state of the Done zone (cf.
--  ../ToDoMVC.md). No widget and no file here: the widget wiring lives
--  in todomvc.adb, the persistence in todomvc_store.

with Ada.Containers.Vectors;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;

package TodoMVC_Model is

   type Todo is record
      Title : Unbounded_String := Null_Unbounded_String;
      Done  : Boolean := False;
   end record;

   package Todo_Vectors is new Ada.Containers.Vectors (Positive, Todo);

   type Todo_List is private;

   Empty_List : constant Todo_List;

   --  Queries ---------------------------------------------------------------

   function Length (List : Todo_List) return Natural;
   --  The number of todos, done ones included

   function Todo_At (List : Todo_List; Index : Positive) return Todo;
   --  The todo at Index in creation order

   function Active_Count (List : Todo_List) return Natural;
   --  The todos still to be done

   function Counter_Text (List : Todo_List) return String;
   --  The status bar counter, pluralized: "0 items left", "1 item
   --  left", "2 items left"

   function Show_Done_List (List : Todo_List) return Boolean;
   --  Whether the Done zone is displayed

   --  Commands --------------------------------------------------------------

   function Add (List : in out Todo_List; Title : String) return Boolean;
   --  Appends a todo, the title trimmed. Returns False, and appends
   --  nothing, on an empty title (nothing to add) and on a title
   --  another todo already carries (a duplicate is refused)

   procedure Set_Done
     (List : in out Todo_List; Index : Positive; Done : Boolean);
   procedure Toggle (List : in out Todo_List; Index : Positive);

   function Rename
     (List : in out Todo_List; Index : Positive; Title : String)
      return Boolean;
   --  Replaces the title, trimmed. An empty title destroys the todo,
   --  and another todo's title is refused, the previous one kept:
   --  both refusals return False, an applied rename returns True

   procedure Delete (List : in out Todo_List; Index : Positive);

   function Delete_And_Succeed
     (List : in out Todo_List; Index : Positive) return Natural;
   --  Deletes the todo, and returns the model index of the todo that
   --  followed it in its own list (done with done, to do with to do),
   --  which is the selection the deletion moves to, or 0 when the
   --  deleted todo was the last of its list

   procedure Clear_Completed (List : in out Todo_List);
   --  The Forget command: the done todos go for good, storage included

   procedure Set_Show_Done_List (List : in out Todo_List; Value : Boolean);
   procedure Clear (List : in out Todo_List);

   function Duplicate (List : Todo_List; Title : String;
                       Ignored : Natural := 0) return Boolean;
   --  Whether another todo than Ignored carries Title, Ignored = 0
   --  meaning none is set aside

private

   type Todo_List is record
      Todos     : Todo_Vectors.Vector;
      Show_Done : Boolean := True;
   end record;

   Empty_List : constant Todo_List :=
     (Todos => Todo_Vectors.Empty_Vector, Show_Done => True);

end TodoMVC_Model;
