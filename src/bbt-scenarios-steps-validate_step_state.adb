-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2024, 2026 Lionel Draghi
-- -----------------------------------------------------------------------------

separate (BBT.Scenarios.Steps)

procedure Validate_Step_State (State               : Parse_State;
                               Loc                 : Location_Type;
                               Verb                : Verbs;
                               Code_Block_Expected : out Boolean)
is
   function Is_Null (S : in Unbounded_String) return Boolean is
   --Fixme: To move in Text_Utilities
      (S = Null_Unbounded_String);
   function No_Subject_String return Boolean is
      (Is_Null (State.Subject_String));
   function No_Object_String return Boolean is
      (Is_Null (State.Object_String));
   function No_Object_File_Name return Boolean is
      (Is_Null (State.Object_File_Name));

begin
   Code_Block_Expected := Lookup (State.Prep, State.Subject_Attr, State.Subject, Verb, State.Object).Code_Block_Expected;

   --  The GUI type step whose text is not a code span but the fenced
   --  block that follows ("I type the following into the `Text`
   --  textbox"): the block carries the entry text
   if State.Action in GUI_Type_Into | GUI_Enter_Into
     and then Is_Null (State.GUI_Entry_Text)
   then
      Code_Block_Expected := True;
   end if;

   case State.Subject is
      when No_Subject | Output_Subj | Text_Subj | Stderr_Subj |
           Window_Subj =>
         null;

      when Exit_Subj =>
         if State.Object = Obj_Text then
            begin
               --  Only checks that the exit code is an integer
               declare
                  Exit_Code : constant Integer :=
                    Integer'Value (To_String (State.Object_String));
                  pragma Unreferenced (Exit_Code);
               begin
                  null;
               end;
            exception
               when Constraint_Error =>
                  IO.Put_Error ("Exit code expected in object phrase, got "
                                & To_String (State.Object_String)'Image, Loc);
            end;
         end if;

      when Env_Var_Subj =>
         if No_Subject_String then
            IO.Put_Error ("Variable name expected in subject phrase (should be between backticks)", Loc);
         end if;

      when File_Subj =>
         if No_Subject_String then
            IO.Put_Error ("File name expected in subject phrase (should be between backticks)", Loc);
            Code_Block_Expected := False;
            -- No sense to have a random error after a syntax error
         end if;

      when Dir_Subj =>
         if No_Subject_String then
            IO.Put_Error ("Dir name expected in subject phrase (should be between backticks)", Loc);
         end if;

   end case;

   case State.Object is
      when No_Object | Obj_Output | Obj_Stderr | Obj_Text | Obj_Command_List
         | Obj_Error | Obj_Window_Name | Obj_Widget_Name | Obj_Widget_State
         | Obj_Widget_Empty | Obj_Widget_Count =>
         null;

      when Obj_File_Name =>
         if No_Object_File_Name then
            IO.Put_Error ("File name expected in object phrase (should be between backticks)", Loc);
            Code_Block_Expected := False;
            -- No sense to have a random error after a syntax error
         end if;

      when Obj_Dir_Name =>
         if No_Object_File_Name then
            IO.Put_Error ("Dir name expected in object phrase (should be between backticks)", Loc);
            Code_Block_Expected := False;
            -- No sense to have a random error after a syntax error
         end if;

   end case;

   if not State.Cmd_List.Is_Empty
      -- This is a "run cmd1 or cmd2 or cmd3" Step
      and Natural (State.Cmd_List.Length) /= (State.Or_Met + 1)
      -- But the number of commands does not match the number of "or"
   then
      IO.Put_Error ("Missing command after last 'or'", Loc);
      Put_Debug_Line ("  0r_Met = " & State.Or_Met'Image &
                      ", Cmd_List_Length = " & State.Cmd_List.Length'Image &
                      ", Cmd_List = " & State.Cmd_List'Image,  Loc);
   end if;

   Put_Debug_Line ("------ Action " & State.Action'Image
                   & ", Cmd_List.Is_Empty = " & State.Cmd_List.Is_Empty'Image
                   & ", No_Object_String = " & No_Object_String'Image, Loc);

   if Verb = Run
     and State.Action = None
   then
      IO.Put_Error ("Command to run not provided (should be between backticks)", Loc);

   elsif Verb in Type_Text | Enter_Text and State.Action = None then
      IO.Put_Error ("Input text not provided (should be between backticks)", Loc);

   elsif State.Action in GUI_Type_Into | GUI_Enter_Into
     and then Is_Null (State.GUI_Entry_Text)
     and then not Code_Block_Expected
   then
      IO.Put_Error
        ("both the text to type and the field name are expected in code"
         & " spans, as in: I type `text` into the `name` textbox", Loc);

   elsif State.Action = GUI_Press_Key
     and then Is_Null (State.Object_String)
   then
      IO.Put_Error
        ("the key to press is expected in a code span, as in"
         & " I press the key `Escape`", Loc);

   elsif State.Action = GUI_Focus_On
     and then (Is_Null (State.Object_String)
               or else State.GUI_Role = Null_Unbounded_String)
   then
      IO.Put_Error
        ("the focus step expects a widget name and a role word, as in"
         & " the focus is on the `Text` textbox", Loc);

   elsif State.Action = GUI_Dialog_Appears
     and then Is_Null (State.Subject_String)
   then
      IO.Put_Error
        ("the dialog name is expected in a code span, as in"
         & " a `Go to Line` dialog eventually appears", Loc);

   elsif State.Action = GUI_Set_Value
     and then (Is_Null (State.Object_String)
                 or else Is_Null (State.GUI_Access_Name))
   then
      --  Run before the payload extraction: the value is still the
      --  object string, the widget name already moved to
      --  GUI_Access_Name by the "to" marker
      IO.Put_Error
        ("both the value and the widget name are expected in code spans, as"
         & " in: I set the `name` `role` to `value`", Loc);

   elsif State.Action in GUI_Increment_Widget | GUI_Decrement_Widget
     and then Is_Null (State.Object_String)
   then
      IO.Put_Error
        ("the widget name and its role word are expected, as in: I"
         & " increment the `name` spinbutton", Loc);

   elsif State.Scope_Expected then
      IO.Put_Error
        ("the scope clause names a container but no role: as in"
         & " `in the `Treble` region`", Loc);

   elsif State.Action = GUI_Widget_Contains_Widget
     and then (Is_Null (State.GUI_Contains_Name)
                 or else Is_Null (State.GUI_Contains_Role)
                 or else Is_Null (State.Object_String)
                 or else Is_Null (State.GUI_Role))
   then
      IO.Put_Error
        ("both the container and the contained widget are expected, as in:"
         & " the `Bass` region contains the `Volume` slider", Loc);
   end if;

   if State.Ignoring_Clause
     and then State.Action not in Output_Is | Output_Contains |
                                  File_Is | File_Contains |
                                  Stderr_Is | Stderr_Contains
   then
      --  Negated comparison steps resolve to the same actions, the
      --  negation being carried by the step polarity
      IO.Put_Error ("the (ignoring ...) clause is only allowed on the"
                    & " comparison steps: is, is not, contains, does not contain...",
                    Loc);
   end if;

end Validate_Step_State;
