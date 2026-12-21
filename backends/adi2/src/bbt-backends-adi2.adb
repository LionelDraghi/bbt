-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026, Lionel Draghi
-- -----------------------------------------------------------------------------

with Ada.Characters.Handling;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;

with BBT_Backends;
with BBT_Backends.Polling;       use BBT_Backends.Polling;
with BBT.Backends.Adi2.Bridge;   use BBT.Backends.Adi2.Bridge;

package body BBT.Backends.Adi2 is

   Last_Snapshot : Unbounded_String := Null_Unbounded_String;

   function Snapshot return Node_Vectors.Vector;
   --  A fresh widget tree, remembered for the diagnostics

   function Snapshot return Node_Vectors.Vector is
      Response : constant String := Widget_Tree;
   begin
      Last_Snapshot := To_Unbounded_String (Response);
      return Parse (Response);
   end Snapshot;

   --  Role and name ------------------------------------------------------

   function Kind_Of
     (Nodes : Node_Vectors.Vector; Index : Natural) return String
   is
      --  The bridge serializes the Ada external tag of the widget
      --  class, which for a generic instantiation reads as "internal
      --  tag at 16#..#: unit.type" — only the last segment names the
      --  widget kind, and the unit part would otherwise steer the
      --  family matches (todomvc.label_list.list_box_widget carries
      --  "label", which is not what it is)
      Kind : constant String := To_String (Nodes.Element (Index).Kind);
      Dot  : constant Natural :=
        Ada.Strings.Fixed.Index (Kind, ".", Ada.Strings.Backward);
   begin
      return (if Dot = 0 then Kind else Kind (Dot + 1 .. Kind'Last));
   end Kind_Of;

   function Role_Matches (Kind, Role : String) return Boolean is
      use Ada.Characters.Handling;
      K : constant String := To_Lower (Kind);
      R : constant String := To_Lower (Role);
   begin
      if R = "listitem" or else R = "option" then
         --  A list box's rows are plain label widgets: the structure
         --  carries the relation the bridge does not expose. The
         --  choice list item (`option`, G050) is the same row.
         return Ada.Strings.Fixed.Index (K, "label") /= 0;
      elsif R = "button" then
         return Ada.Strings.Fixed.Index (K, "button") /= 0
           and then Ada.Strings.Fixed.Index (K, "switch") = 0;
      elsif R = "toggle button" then
         return Ada.Strings.Fixed.Index (K, "switch") /= 0;
      elsif R = "checkbox" then
         --  Adi2 has no distinct check box: its switch is the
         --  two-state control of the toolkit, toggled by a click and
         --  reporting its state as the widget's selected one
         return Ada.Strings.Fixed.Index (K, "switch") /= 0;
      elsif R = "textbox" then
         return Ada.Strings.Fixed.Index (K, "text_input") /= 0;
      elsif R = "list" or else R = "listbox" then
         return Ada.Strings.Fixed.Index (K, "list_box") /= 0;
      elsif R = "spinbutton" then
         --  Adi2 has no spin button: the typed value input is the
         --  toolkit's widget carrying a number the user types or steps
         return Ada.Strings.Fixed.Index (K, "value_input") /= 0;
      elsif R = "region" then
         --  Adi2 has no section widget: a region is a plain box, the
         --  named container a designer groups controls in, its name
         --  the widget label the bridge reports
         return Ada.Strings.Fixed.Index (K, "box") /= 0
           and then Ada.Strings.Fixed.Index (K, "list_box") = 0;
      else
         return Ada.Strings.Fixed.Index (K, R) /= 0;
      end if;
   end Role_Matches;

   function Inside_A_List
     (Nodes : Node_Vectors.Vector; Index : Natural) return Boolean is
      Path : Unbounded_String := Nodes.Element (Index).Path;
   begin
      loop
         Path := To_Unbounded_String (Parent_Path (To_String (Path)));
         exit when Path = Null_Unbounded_String;
         declare
            Parent : constant Natural :=
              Find_By_Path (Nodes, To_String (Path));
         begin
            exit when Parent = 0;
            if Role_Matches (Kind_Of (Nodes, Parent), "list") then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Inside_A_List;

   function Following_Path (Path : String) return String;
   --  The path of the next tree sibling

   function Following_Path (Path : String) return String is
      Dot : constant Natural :=
        Ada.Strings.Fixed.Index (Path, ".", Ada.Strings.Backward);
      First_Of_Last : constant Positive :=
        (if Dot = 0 then Path'First else Dot + 1);
      Index : constant Positive :=
        Positive'Value (Path (First_Of_Last .. Path'Last)) + 1;
      Image : constant String :=
        Ada.Strings.Fixed.Trim (Positive'Image (Index), Ada.Strings.Both);
   begin
      return (if Dot = 0 then Image else Path (Path'First .. Dot) & Image);
   exception
      when Constraint_Error =>
         return "";
   end Following_Path;

   function Preceding_Label_Names
     (Nodes : Node_Vectors.Vector; Index : Natural; Name : String)
      return Boolean;
   --  Whether the label that immediately precedes Nodes (Index) in tree
   --  order carries Name

   function Preceding_Label_Names
     (Nodes : Node_Vectors.Vector; Index : Natural; Name : String)
      return Boolean is
   begin
      for J in Nodes.First_Index .. Nodes.Last_Index loop
         if Shown (Nodes, J)
           and then Role_Matches (Kind_Of (Nodes, J), "label")
           and then Name_Of (Nodes.Element (J)) = Name
           and then Following_Path (To_String (Nodes.Element (J).Path))
                    = To_String (Nodes.Element (Index).Path)
         then
            return True;
         end if;
      end loop;
      return False;
   end Preceding_Label_Names;

   function Title_Names
     (Nodes : Node_Vectors.Vector; Index : Natural; Name : String)
      return Boolean;
   --  Whether the first text-carrying descendant of Nodes (Index)
   --  carries Name. A dialog is named by its title, and the bridge
   --  puts it on a child label, the dialog node itself holding
   --  neither text nor label (measured on the Mixer's confirmation:
   --  overlay1 carries nothing, overlay1.1.1 carries the title)

   function Title_Names
     (Nodes : Node_Vectors.Vector; Index : Natural; Name : String)
      return Boolean
   is
      Under : constant String := To_String (Nodes.Element (Index).Path);
   begin
      --  The nodes come in tree order, the root first: the subtree of
      --  Index follows it, so the first text-carrying descendant met
      --  is the title, whatever the labels painted after it
      for J in Index + 1 .. Nodes.Last_Index loop
         exit when not Is_Descendant (To_String (Nodes.Element (J).Path),
                                      Under);
         if Name_Of (Nodes.Element (J)) /= "" then
            return Name_Of (Nodes.Element (J)) = Name;
         end if;
      end loop;
      return False;
   end Title_Names;

   function Raw_Named_Node
     (Nodes      : Node_Vectors.Vector;
      Role, Name : String;
      Under      : String)
      return Natural
   is
      --  Under restricts the search to the subtree of that path
      --  prefix (its descendants, the container excluded)
      function In_Scope (Index : Natural) return Boolean is
        (Under = ""
         or else Ada.Strings.Fixed.Index
                   (To_String (Nodes.Element (Index).Path), Under) = 1);
   begin
      for I in Nodes.First_Index .. Nodes.Last_Index loop
         if Shown (Nodes, I)
           and then In_Scope (I)
           and then Role_Matches (Kind_Of (Nodes, I), Role)
         then
            if Role_Matches (Kind_Of (Nodes, I), "textbox")
              or else Role_Matches (Kind_Of (Nodes, I), "list")
              or else Role_Matches (Kind_Of (Nodes, I), "slider")
              or else Role_Matches (Kind_Of (Nodes, I), "spinbutton")
            then
               --  A widget carrying no text of its own -- a field, a
               --  list, a valued widget (a slider reports no text, a
               --  spinbutton reports its value) -- is named by the
               --  label that precedes it: the label's next sibling is
               --  the widget itself
               if Preceding_Label_Names (Nodes, I, Name) then
                  return I;
               end if;
            elsif Role_Matches (Kind_Of (Nodes, I), "listitem") then
               if Inside_A_List (Nodes, I)
                 and then Name_Of (Nodes.Element (I)) = Name
               then
                  return I;
               end if;
            elsif Role_Matches (Kind_Of (Nodes, I), "dialog") then
               --  A dialog carries no name of its own: it is named by
               --  the title it paints (cf. Title_Names)
               if Title_Names (Nodes, I, Name) then
                  return I;
               end if;
            elsif Name_Of (Nodes.Element (I)) = Name then
               return I;
            end if;
         end if;
      end loop;
      return 0;
   end Raw_Named_Node;

   Scope_Role : Unbounded_String := Null_Unbounded_String;
   Scope_Name : Unbounded_String := Null_Unbounded_String;
   --  The container of the scope clause of the step being run: the
   --  lookup of the step is restricted to its subtree (cf.
   --  Set_Scope, and the runner that sets and clears it)

   function Named_Node
     (Nodes : Node_Vectors.Vector;
      Role, Name : String;
      Under      : String := "")
      return Natural
   is
   begin
      if Under /= "" then
         return Raw_Named_Node (Nodes, Role, Name, Under);

      elsif Scope_Name = Null_Unbounded_String then
         return Raw_Named_Node (Nodes, Role, Name, "");

      else
         --  The bridge serializes a flat list of nodes, each one
         --  carrying its tree path: the container's descendants are
         --  the nodes whose path it prefixes. A container that is not
         --  found matches nothing — a scoped lookup never falls back
         --  to the whole tree.
         declare
            Container  : constant Natural :=
                           Raw_Named_Node
                             (Nodes, To_String (Scope_Role),
                              To_String (Scope_Name), "");
            Under_Path : constant String :=
                           (if Container = 0 then ""
                            else To_String (Nodes.Element (Container).Path)
                                 & ".");
         begin
            if Container = 0 then
               return 0;
            end if;
            return Raw_Named_Node (Nodes, Role, Name, Under_Path);
         end;
      end if;
   end Named_Node;

   function Named_Node (Role, Name : String) return Natural is
     (Named_Node (Snapshot, Role, Name));

   --  Operations ---------------------------------------------------------

   overriding procedure Launch
     (The_Backend : in out Adi2_Backend; Binary_Path : String) is
   begin
      Bridge.Launch (Binary_Path);
   end Launch;

   overriding procedure Shutdown (The_Backend : in out Adi2_Backend) is
   begin
      Bridge.Shutdown;
   end Shutdown;

   overriding function Window_Appears
     (The_Backend : Adi2_Backend; Expected_Title : String := "")
      return Boolean
   is
      function Try return Boolean is
         Nodes : constant Node_Vectors.Vector := Snapshot;
         Root  : constant Natural := Find_By_Path (Nodes, "");
      begin
         return Root /= 0
           and then Shown (Nodes, Root)
           and then (Expected_Title = ""
                     or else Name_Of (Nodes.Element (Root)) = Expected_Title);
      end Try;
      function Poll is new Eventually (Try);
   begin
      return Poll;
   end Window_Appears;

   overriding function Observed_Title
     (The_Backend : Adi2_Backend) return String
   is
      Nodes : constant Node_Vectors.Vector := Parse (To_String (Last_Snapshot));
      Root  : constant Natural := Find_By_Path (Nodes, "");
   begin
      if Root = 0 then
         return "";
      end if;
      return Name_Of (Nodes.Element (Root));
   end Observed_Title;

   overriding function Window_Contains
     (The_Backend : Adi2_Backend; Expected : String) return Boolean
   is
      function Try return Boolean is
         Nodes : constant Node_Vectors.Vector := Snapshot;
      begin
         for I in Nodes.First_Index .. Nodes.Last_Index loop
            if Shown (Nodes, I)
              and then Contains (Name_Of (Nodes.Element (I)), Expected)
            then
               return True;
            end if;
         end loop;
         return False;
      end Try;
      function Poll is new Eventually (Try);
   begin
      return Poll;
   end Window_Contains;

   overriding function Widget_Named
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean
   is
      function Try return Boolean is
        (Named_Node (Role, Name) /= 0);
      function Poll is new Eventually (Try);
   begin
      return Poll;
   end Widget_Named;

   overriding function Widget_Enabled
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean
   is
      function Try return Boolean is
         Nodes  : constant Node_Vectors.Vector := Snapshot;
         Target : constant Natural := Named_Node (Nodes, Role, Name);
      begin
         --  Not found reads False, never silently enabled: the
         --  existence check is the preceding scenario step
         return Target /= 0 and then not Nodes.Element (Target).Disabled;
      end Try;
      function Poll is new Eventually (Try);
   begin
      return Poll;
   end Widget_Enabled;

   overriding function Widget_Selected
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean
   is
      function Try return Boolean is
         Nodes  : constant Node_Vectors.Vector := Snapshot;
         Target : constant Natural := Named_Node (Nodes, Role, Name);
      begin
         --  Not found reads False, never silently selected, like the
         --  enabled state: the existence check is the preceding step
         return Target /= 0 and then Nodes.Element (Target).Selected;
      end Try;
      function Poll is new Eventually (Try);
   begin
      return Poll;
   end Widget_Selected;

   overriding function Widget_Checked
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean
   is
      function Try return Boolean is
         Nodes  : constant Node_Vectors.Vector := Snapshot;
         Target : constant Natural := Named_Node (Nodes, Role, Name);
      begin
         --  Not found reads False, never silently checked, like the
         --  selected state: the existence check is the preceding step
         if Target = 0 then
            return False;
         end if;
         --  Adi2 carries no checked state: its switch, the widget the
         --  `checkbox` role resolves to, keeps its toggled state in
         --  the selected one
         if Role_Matches (Kind_Of (Nodes, Target), "switch") then
            return Nodes.Element (Target).Selected;
         end if;
         return Nodes.Element (Target).Checked;
      end Try;
      function Poll is new Eventually (Try);
   begin
      return Poll;
   end Widget_Checked;

   overriding function Press_Widget
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean
   is
      function Present return Boolean is
        (Named_Node (Role, Name) /= 0);
      --  The press is not replayed on retry: it is sent once the
      --  widget is there, and its own outcome is reported
      function Press_Once return Boolean is
         Nodes  : constant Node_Vectors.Vector := Snapshot;
         Target : constant Natural := Named_Node (Nodes, Role, Name);
      begin
         if Target = 0 then
            return False;
         end if;
         declare
            Id : constant String :=
              Ada.Strings.Fixed.Trim
                (Natural'Image (Nodes.Element (Target).Id), Ada.Strings.Both);
         begin
            return Ok (Run_Command
                         ("click_widget", '"' & "id" & '"' & ":" & Id));
         end;
      end Press_Once;
      function Poll is new Eventually_Get (Present  => Present,
                                          Observed => Press_Once);
   begin
      return Poll;
   end Press_Widget;

   overriding function Widget_Contains
     (The_Backend : Adi2_Backend; Role, Name, Expected : String)
      return Boolean
   is
      function Try return Boolean is
         Nodes    : constant Node_Vectors.Vector := Snapshot;
         Target   : constant Natural := Named_Node (Nodes, Role, Name);
         Sub_Path : Unbounded_String;
      begin
         if Target = 0 then
            return False;
         end if;
         Sub_Path := Nodes.Element (Target).Path;
         for I in Nodes.First_Index .. Nodes.Last_Index loop
            if Is_Descendant (To_String (Nodes.Element (I).Path),
                              To_String (Sub_Path))
              and then Shown (Nodes, I)
              and then Contains (Name_Of (Nodes.Element (I)), Expected)
            then
               return True;
            end if;
         end loop;
         return False;
      end Try;
      function Poll is new Eventually (Try);
   begin
      return Poll;
   end Widget_Contains;

   overriding function Widget_Is_Empty
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean
   is
      function Try return Boolean is
         Nodes  : constant Node_Vectors.Vector := Snapshot;
         Target : constant Natural := Named_Node (Nodes, Role, Name);
      begin
         return Target /= 0 and then Nodes.Element (Target).Child_Count = 0;
      end Try;
      function Poll is new Eventually (Try);
   begin
      return Poll;
   end Widget_Is_Empty;

   overriding function Widget_Value_Is_Empty
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean
   is
      function Try return Boolean is
         Nodes  : constant Node_Vectors.Vector := Snapshot;
         Target : constant Natural := Named_Node (Nodes, Role, Name);
      begin
         --  The field's emptiness is its value's (G080's field
         --  family): the bridge reports the widget's own text apart
         --  from its label overlay (cf. Name_Of), the value is the
         --  Text member
         return Target /= 0
           and then Length (Nodes.Element (Target).Text) = 0;
      end Try;
      function Poll is new Eventually (Try);
   begin
      return Poll;
   end Widget_Value_Is_Empty;

   overriding function Widget_Contains_Widget
     (The_Backend : Adi2_Backend;
      Role        : String;
      Name        : String;
      Inner_Role  : String;
      Inner_Name  : String)
      return Boolean
   is
      function Try return Boolean is
         Nodes  : constant Node_Vectors.Vector := Snapshot;
         Target : constant Natural := Named_Node (Nodes, Role, Name);
         --  The bridge serializes a flat list of nodes, each one
         --  carrying its tree path: the descendants of the container
         --  are the nodes whose path it prefixes. The search of the
         --  contained widget is scoped on that prefix, so that two
         --  regions' same-named controls are told apart.
         Under  : constant String :=
           (if Target = 0 then ""
            else To_String (Nodes.Element (Target).Path) & ".");
      begin
         if Target = 0 then
            return False;
         end if;
         return Named_Node (Nodes, Inner_Role, Inner_Name, Under) /= 0;
      end Try;
      function Poll is new Eventually (Try);
   begin
      return Poll;
   end Widget_Contains_Widget;

   overriding function Widget_Item_Count
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Natural
   is
      Result : Natural := 0;
      function Try return Boolean is
         Nodes  : constant Node_Vectors.Vector := Snapshot;
         Target : constant Natural := Named_Node (Nodes, Role, Name);
      begin
         Result :=
           (if Target = 0 then 0 else Nodes.Element (Target).Child_Count);
         return Target /= 0;
      end Try;
      function Poll is new Eventually (Try);
      Found : constant Boolean := Poll;
      pragma Unreferenced (Found);
   begin
      return Result;
   end Widget_Item_Count;

   overriding procedure Set_Scope
     (The_Backend : in out Adi2_Backend; Role : String; Name : String)
   is
      pragma Unreferenced (The_Backend);
   begin
      Scope_Role := To_Unbounded_String (Role);
      Scope_Name := To_Unbounded_String (Name);
   end Set_Scope;

   overriding procedure Clear_Scope (The_Backend : in out Adi2_Backend) is
      pragma Unreferenced (The_Backend);
   begin
      Scope_Role := Null_Unbounded_String;
      Scope_Name := Null_Unbounded_String;
   end Clear_Scope;

   overriding procedure Type_Into
     (The_Backend : in out Adi2_Backend;
      Role        : String;
      Name        : String;
      Text        : String)
   is
      Nodes  : constant Node_Vectors.Vector := Snapshot;
      Target : constant Natural := Named_Node (Nodes, Role, Name);
   begin
      if Target = 0 then
         raise No_Backend_Available
           with "no " & Role & " named " & Name & " in the Adi2 widget tree";
      end if;
      declare
         Id : constant String :=
           Ada.Strings.Fixed.Trim
             (Natural'Image (Nodes.Element (Target).Id), Ada.Strings.Both);
         Answer : constant String :=
           Run_Command
             ("set_text",
              '"' & "id" & '"' & ":" & Id & ","
              & '"' & "text" & '"' & ":" & '"' & Text & '"');
      begin
         if not Ok (Answer) then
            raise No_Backend_Available
              with "the Adi2 bridge refused to set the value of " & Name;
         end if;
      end;
   end Type_Into;

   overriding procedure Enter_Into
     (The_Backend : in out Adi2_Backend;
      Role        : String;
      Name        : String;
      Text        : String)
   is
      Nodes  : constant Node_Vectors.Vector := Snapshot;
      Target : constant Natural := Named_Node (Nodes, Role, Name);
   begin
      if Target = 0 then
         raise No_Backend_Available
           with "no " & Role & " named " & Name & " in the Adi2 widget tree";
      end if;
      declare
         Id : constant String :=
           Ada.Strings.Fixed.Trim
             (Natural'Image (Nodes.Element (Target).Id), Ada.Strings.Both);
      begin
         Type_Into (The_Backend, Role, Name, Text);
         if not Ok (Run_Command
                      ("set_focus", '"' & "id" & '"' & ":" & Id))
           or else not Ok (Run_Command
                             ("send_keys",
                              '"' & "keys" & '"' & ":" & '"' & "{Return}" & '"'))
         then
            raise No_Backend_Available
              with "the Adi2 bridge could not commit the field " & Name;
         end if;
      end;
   end Enter_Into;

   overriding procedure Set_Value
     (The_Backend : in out Adi2_Backend;
      Role        : String;
      Name        : String;
      Value       : String)
   is
      pragma Unreferenced (The_Backend, Role, Name);
   begin
      --  The Adi2 bridge serializes one text per widget and the
      --  disabled/selected states, no value: a set on a valued widget
      --  (slider, spinbutton) is not representable in the Adi2
      --  projection (cf. the Mixer witness constraints)
      raise No_Backend_Available
        with "the Adi2 bridge serializes no value: cannot set " & Name
           & " to " & Value & " (cf. the Mixer witness constraints)";
   end Set_Value;

   overriding function Increment_Widget
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend, Role, Name);
   begin
      --  Not representable: the bridge serializes no value (cf.
      --  Set_Value)
      return False;
   end Increment_Widget;

   overriding function Decrement_Widget
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend, Role, Name);
   begin
      --  Not representable, symmetric (cf. Increment_Widget)
      return False;
   end Decrement_Widget;

   overriding function Close_Window
     (The_Backend : Adi2_Backend; Title : String := "")
      return Boolean
   is
      pragma Unreferenced (Title);
   begin
      if Bridge.Quit (BBT_Backends.Harness_Deadline) then
         return True;
      end if;
      --  The application's own close path refused or never answered:
      --  the process-level close is the documented fallback
      Bridge.Shutdown;
      return True;
   end Close_Window;

   overriding function Focused_Widget_Is
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean
   is
      pragma Unreferenced (The_Backend);
      Answer : constant String := Run_Command ("get_focus", "");
   begin
      if not Ok (Answer) then
         raise No_Backend_Available
           with "the Adi2 bridge did not answer the focus read (cf. G030)";
      end if;
      --  The bridge answers the focused widget itself: its path names
      --  the node to compare with. The name is read from the widget
      --  tree snapshot, not from that answer, so that the focused
      --  widget is named and roled exactly as the other steps name it
      --  — a field carrying no text of its own is named by the label
      --  preceding it, which the focus answer alone does not tell
      declare
         Focused : constant String := Member_Value (Answer, "path");
         Nodes   : constant Node_Vectors.Vector := Snapshot;
         Target  : constant Natural := Named_Node (Nodes, Role, Name);
      begin
         if Focused = "" or else Target = 0 then
            return False;
         end if;
         return To_String (Nodes.Element (Target).Path) = Focused;
      end;
   end Focused_Widget_Is;

   overriding procedure Press_Key
     (The_Backend : in out Adi2_Backend; Keys : String)
   is
      pragma Unreferenced (The_Backend);

      function Key_Token (Name : String) return String;
      --  The bridge's token for the named key ("{Return}",
      --  "{Escape}", "{F10}"), the character itself for a single
      --  printable one, "" when the bridge cannot send it

      function Key_Token (Name : String) return String is
         use Ada.Characters.Handling;
         N : constant String := To_Lower (Name);
      begin
         if    N = "return" or else N = "enter" then
            return "{Return}";
         elsif N = "escape" or else N = "esc" then
            return "{Escape}";
         elsif N = "backspace" then
            return "{Backspace}";
         elsif N = "tab" then
            return "{Tab}";
         elsif N = "space" then
            return "{Space}";
         elsif N = "delete" or else N = "del" then
            return "{Delete}";
         elsif N = "home" then
            return "{Home}";
         elsif N = "end" then
            return "{End}";
         elsif N = "pageup" or else N = "page up" then
            return "{PageUp}";
         elsif N = "pagedown" or else N = "page down" then
            return "{PageDown}";
         elsif N = "up" then
            return "{Up}";
         elsif N = "down" then
            return "{Down}";
         elsif N = "left" then
            return "{Left}";
         elsif N = "right" then
            return "{Right}";
         elsif N'Length in 2 .. 3
           and then N (N'First) = 'f'
           and then (for all C of N (N'First + 1 .. N'Last)
                     => C in '0' .. '9')
         then
            --  The tokens F1 to F12 carry the name as written
            return "{" & Name & "}";
         elsif N'Length = 1
           and then (N (N'First) in 'a' .. 'z' | '0' .. '9')
         then
            --  A printable character goes through as text input
            return Name;
         else
            return "";
         end if;
      end Key_Token;

      Name  : constant String :=
                Ada.Strings.Fixed.Trim (Keys, Ada.Strings.Both);
      Token : constant String := Key_Token (Name);
   begin
      if Ada.Strings.Fixed.Index (Name, "+") /= 0 then
         raise No_Backend_Available
           with "the Adi2 bridge injects no modifier combination: cannot"
              & " press """ & Keys & """ (cf. G060)";
      end if;
      if Token = "" then
         raise No_Backend_Available
           with "unknown key name """ & Name & """ in """ & Keys
              & """ (the Adi2 bridge sends the named keys and the single"
              & " letters and digits, cf. G060)";
      end if;
      if not Ok (Run_Command
                   ("send_keys",
                    '"' & "keys" & '"' & ":" & '"' & Token & '"'))
      then
         raise No_Backend_Available
           with "the Adi2 bridge refused to inject """ & Keys
              & """ (cf. G060)";
      end if;
   end Press_Key;

end BBT.Backends.Adi2;
