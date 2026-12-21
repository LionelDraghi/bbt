-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2024, Lionel Draghi
-- -----------------------------------------------------------------------------

--  Body of the GUI backends root: dispatch every GUI operation to the
--  Selected backend access, cf. the spec comment, or return the
--  backend-less value. Selected is set at startup by the backend
--  executable main (cf. docs/dev/design_discussions.md (D16));
--  the default is no backend.

package body BBT.Backends is

   procedure Launch (Binary_Path : String) is
   begin
      if Selected = null then
         raise No_Backend_Available
           with "no GUI backend available: select one with --backend=<kind>";
      else
         Selected.Launch (Binary_Path);
      end if;
   end Launch;

   procedure Shutdown is
   begin
      if Selected /= null then
         Selected.Shutdown;
      end if;
   end Shutdown;

   function Window_Appears (Expected_Title : String := "") return Boolean is
   begin
      if Selected = null then
         return False;
      else
         return Selected.Window_Appears (Expected_Title);
      end if;
   end Window_Appears;

   function Observed_Title return String is
   begin
      if Selected = null then
         return "";
      else
         return Selected.Observed_Title;
      end if;
   end Observed_Title;

   function Window_Contains (Expected : String) return Boolean is
   begin
      if Selected = null then
         return False;
      else
         return Selected.Window_Contains (Expected);
      end if;
   end Window_Contains;

   function Widget_Named (Role : String; Name : String) return Boolean is
   begin
      if Selected = null then
         return False;
      else
         return Selected.Widget_Named (Role, Name);
      end if;
   end Widget_Named;

   function Widget_Enabled
     (Role : String; Name : String) return Boolean
   is
   begin
      if Selected = null then
         return False;
      else
         return Selected.Widget_Enabled (Role, Name);
      end if;
   end Widget_Enabled;

   function Widget_Selected
     (Role : String; Name : String) return Boolean
   is
   begin
      if Selected = null then
         return False;
      else
         return Selected.Widget_Selected (Role, Name);
      end if;
   end Widget_Selected;

   function Widget_Checked
     (Role : String; Name : String) return Boolean
   is
   begin
      if Selected = null then
         return False;
      else
         return Selected.Widget_Checked (Role, Name);
      end if;
   end Widget_Checked;

   function Press_Widget (Role : String; Name : String) return Boolean is
   begin
      if Selected = null then
         return False;
      else
         return Selected.Press_Widget (Role, Name);
      end if;
   end Press_Widget;

   function Widget_Contains
     (Role, Name, Expected : String) return Boolean
   is
   begin
      if Selected = null then
         return False;
      else
         return Selected.Widget_Contains (Role, Name, Expected);
      end if;
   end Widget_Contains;

   function Widget_Contains_Widget
     (Role, Name, Inner_Role, Inner_Name : String) return Boolean
   is
   begin
      if Selected = null then
         return False;
      else
         return Selected.Widget_Contains_Widget
           (Role, Name, Inner_Role, Inner_Name);
      end if;
   end Widget_Contains_Widget;

   function Is_Field_Role (Role : String) return Boolean is
     (Role = "textbox");
   --  The field family of the is empty semantics (G080): the
   --  emptiness of a field is its value's, not its structure's —
   --  the least surprise for a human reader

   function Is_Item_Role (Role : String) return Boolean is
     (Role = "list" or else Role = "listbox");
   --  The item family: the emptiness of a list is its items'

   function Widget_Is_Empty (Role : String; Name : String) return Boolean is
   begin
      if Selected = null then
         return False;
      elsif Is_Field_Role (Role) then
         return Selected.Widget_Value_Is_Empty (Role, Name);
      elsif Is_Item_Role (Role) then
         return Selected.Widget_Is_Empty (Role, Name);
      else
         raise No_Backend_Available
           with "the " & Role & " """ & Name & """ is neither empty nor"
             & " full of anything: is empty means no text for a field,"
             & " no item for a list (G080)";
      end if;
   end Widget_Is_Empty;

   function Widget_Item_Count (Role : String; Name : String) return Natural is
   begin
      if Selected = null then
         return 0;
      else
         return Selected.Widget_Item_Count (Role, Name);
      end if;
   end Widget_Item_Count;

   function Focused_Widget_Is (Role : String; Name : String) return Boolean is
   begin
      if Selected = null then
         return False;
      else
         return Selected.Focused_Widget_Is (Role, Name);
      end if;
   end Focused_Widget_Is;

   procedure Press_Key (Keys : String) is
   begin
      if Selected = null then
         raise No_Backend_Available
           with "no GUI backend available: select one with --backend=<kind>";
      else
         Selected.Press_Key (Keys);
      end if;
   end Press_Key;

   procedure Set_Scope (Role : String; Name : String) is
   begin
      if Selected /= null then
         Selected.Set_Scope (Role, Name);
      end if;
   end Set_Scope;
   procedure Clear_Scope is
   begin
      if Selected /= null then
         Selected.Clear_Scope;
      end if;
   end Clear_Scope;

   function Type_Into
     (Role : String; Name : String; Text : String) return Boolean
   is
   begin
      if Selected = null then
         return False;
      else
         Selected.Type_Into (Role, Name, Text);
         return True;
      end if;
   end Type_Into;

   function Enter_Into
     (Role : String; Name : String; Text : String) return Boolean
   is
   begin
      if Selected = null then
         return False;
      else
         Selected.Enter_Into (Role, Name, Text);
         return True;
      end if;
   end Enter_Into;

   procedure Set_Value
     (Role : String; Name : String; Value : String)
   is
   begin
      if Selected = null then
         raise No_Backend_Available
           with "no GUI backend available: select one with --backend=<kind>";
      else
         Selected.Set_Value (Role, Name, Value);
      end if;
   end Set_Value;

   function Increment_Widget
     (Role : String; Name : String) return Boolean
   is
   begin
      if Selected = null then
         return False;
      else
         return Selected.Increment_Widget (Role, Name);
      end if;
   end Increment_Widget;

   function Decrement_Widget
     (Role : String; Name : String) return Boolean
   is
   begin
      if Selected = null then
         return False;
      else
         return Selected.Decrement_Widget (Role, Name);
      end if;
   end Decrement_Widget;

   function Close_Window (Title : String := "") return Boolean is
   begin
      if Selected = null then
         return False;
      else
         return Selected.Close_Window (Title);
      end if;
   end Close_Window;

end BBT.Backends;
