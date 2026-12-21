-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2024, Lionel Draghi
-- -----------------------------------------------------------------------------

with Ada.Characters.Latin_1;

with BBT.Created_File_List,
     BBT.Execution_Control,
     BBT.Model,
     BBT.Model.Documents,
     BBT.Model.Features,
     BBT.Model.Scenarios,
     BBT.Model.Steps,
     BBT.IO,
     BBT.Settings,
     BBT.Status_Bar,
     BBT.Tests.Actions.Commands,
     BBT.Tests.Actions.Environment,
     BBT.Tests.Actions.File_Operations,
     BBT.Tests.Actions.Output_Checks,
     BBT.Tests.Actions.Setup,
     BBT.Backends,
     File_Utilities,
     Text_Utilities;

use BBT.Created_File_List,
    BBT.Execution_Control,
    BBT.Model,
    BBT.Model.Documents,
    BBT.Model.Features,
    BBT.Model.Scenarios,
    BBT.Model.Steps,
    BBT.IO,
    BBT.Tests.Actions.Commands,
    BBT.Tests.Actions.Environment,
    BBT.Tests.Actions.Output_Checks,
    BBT.Tests.Actions.Setup,
    BBT.Backends,
    BBT.Writers,
    Text_Utilities;

with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;

with GNAT.Traceback.Symbolic;

package body BBT.Tests.Runner is

   -- --------------------------------------------------------------------------
   procedure Put_Debug_Line (Item      : String;
                             Location  : Location_Type    := No_Location;
                             Verbosity : Verbosity_Levels := Debug;
                             Topic     : Extended_Topics  := IO.Runner)
                             renames BBT.IO.Put_Line;
   pragma Warnings (Off, Put_Debug_Line);

   -- --------------------------------------------------------------------------
   function Subject_Or_Object_String (Step : Step_Type'Class) return String is
     (To_String (if Step.Data.Object_File_Name = Null_Unbounded_String then
           Step.Data.Subject_String else Step.Data.Object_File_Name));
   -- Fixme: Clearly not confortable with that function, it's magic.

   -- --------------------------------------------------------------------------
   function Entry_Text (Step : Step_Type'Class) return String is
      --  What a GUI type or enter step carries into the field: the code
      --  span, or, when the step states "the following", the fenced
      --  block that follows it (cf. the GUI type step grammar)
      Block : constant String :=
                Text_Utilities.To_String (Step.Data.File_Content);
   begin
      if Step.Data.GUI_Entry_Text /= Null_Unbounded_String then
         return To_String (Step.Data.GUI_Entry_Text);
      end if;
      --  The block's lines carry a line feed each: the entry keeps the
      --  ones between them, not the one that ends the block
      if Block'Length > 0
        and then Block (Block'Last) = Ada.Characters.Latin_1.LF
      then
         return Block (Block'First .. Block'Last - 1);
      end if;
      return Block;
   end Entry_Text;


   -- --------------------------------------------------------------------------
   procedure Run_Step (Step      : in out Step_Type'Class;
                       Run_Error :    out Boolean;
                       Verbosity : Verbosity_Levels);
   procedure Run_Scenario (Scen : in out Scenario_Type'Class);
   -- run only the scenario, not Doc and / or Feature Background.
   procedure Run_Background (Scen : in out Scenario_Type'Class);
   -- run only Doc and / or Feature Background, not the scenario himself.
   procedure Run_Doc_Background (Scen : in out Scenario_Type'Class);
   procedure Run_Feature_Background (Scen : in out Scenario_Type'Class);
   procedure Run_Scenario_List (L : in out Scenario_Lists.Vector);

   -- --------------------------------------------------------------------------
   procedure Run_Step (Step      : in out Step_Type'Class;
                       Run_Error :    out Boolean;
                       Verbosity : Verbosity_Levels)
   is
      Spawn_OK    : Boolean;
      Return_Code : Integer;
      Output      : constant String :=
                      Output_File_Name (Parent_Doc (Step).all);
      Error_Output : constant String :=
                       Output (Output'First .. Output'Last - 4) & ".err";
      -- Output ends with ".out"

      function Checks_Error_Output return Boolean is
         (for some S of Parent (Step).Step_List =>
             S.Data.Action in Stderr_Is
                            | Stderr_Contains
                            | Stderr_Not_Empty);
      -- When the scenario checks the error output, the commands it runs
      -- write their standard error to Error_Output, and their standard
      -- output alone to Output.

      function Error_Output_Name return String is
        (if Checks_Error_Output then Error_Output else "");

      function Interactive_Scenario return Boolean is
        (for some S of Parent (Step).Step_List =>
            S.Data.Action in Type_Text | Enter_Text);
      --  A scenario that sends text to a running command starts it without
      --  waiting for its termination.

   begin
      Run_Error := False;

      if Step.Filtered then
         Put_Debug_Line
           ("  ====== Skipping filtered step " & Step.Data.Src_Code'Image);
         return;
      end if;

      Set_Start_Time (Step);

      if Step.Has_Syntax_Error then
      -- Fixme: defensive code that should be replaced by
      -- an assertion.
         Put_Warning ("Skipping step with syntax error", Step.Location);
         Run_Error := True;
         return;
      end if;

      Put_Debug_Line ("  ====== Running Step " & Step.Data.Src_Code'Image);

      --  When the scenario feeds a running command, the steps have to
      --  synchronize with it before running:
      if Interactive_Command_Running then
         if Step.Data.Action in Type_Text | Enter_Text then
            null;
            --  Send_Input does its own synchronization

         elsif Step.Data.Action in Output_Is
                                 | Output_Contains
                                 | Output_Matches
                                 | Output_Not_Empty
                                 | Stderr_Is
                                 | Stderr_Contains
                                 | Stderr_Not_Empty
         then
            --  The output of a still running command is checked once its
            --  response to the last input is complete.
            Wait_Response;
            Check_Deadline (Step      => Step,
                            Verbosity => Verbosity,
                            OK        => Spawn_OK);
            if not Spawn_OK then
               Run_Error := True;
               Set_End_Time (Step);
               return;
            end if;

         else
            --  Any other step requires the command to have terminated
            --  before running.
            Wait_Command_End (Step      => Step,
                              Verbosity => Verbosity,
                              OK        => Spawn_OK);
            if not Spawn_OK then
               Run_Error := True;
               Set_End_Time (Step);
               return;
            end if;
         end if;
      end if;

      --  A deferred exit status check (cf. the design discussion D2) is
      --  resolved as soon as the command has terminated: on failure, the
      --  result is reported on the successfully run step, and the
      --  current step is not executed. The type and enter steps resolve
      --  it inside Send_Input, once the command termination is observed.
      if Deferred_Exit_Check_Pending
        and then not Interactive_Command_Running
      then
         Resolve_Deferred_Exit_Check (Verbosity, Spawn_OK);
         if not Spawn_OK then
            Run_Error := True;
            Set_End_Time (Step);
            return;
         end if;
      end if;

      if Step.Data.Action in Output_Is
                           | Output_Contains
                           | Output_Matches
                           | Output_Not_Empty
                           | Stderr_Is
                           | Stderr_Contains
                           | Stderr_Not_Empty
      then
         -- The output file may not exist, for instance when the command
         -- of a previous run step could not be spawned, and the run
         -- continued (--keep_going): report a clean error on the step
         -- instead of raising NAME_ERROR in Get_Text.
         declare
            File_Name : constant String :=
                          (if Step.Data.Action in Stderr_Is
                                                      | Stderr_Contains
                                                      | Stderr_Not_Empty
                           then Error_Output else Output);
         begin
            if not Ada.Directories.Exists (File_Name) then
               Put_Step_Result (Step     => Step,
                                Success  => False,
                                Fail_Msg => "cannot open "
                                  & Ada.Directories.Simple_Name (File_Name)
                                  & ": the command did not run",
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
               Run_Error := True;
               Set_End_Time (Step);
               return;
            end if;
         end;
      end if;

      if Step.Data.Action = Run_Cmd
        and then BBT.Backends.Selected /= null
      then
         --  GUI launch (cf. docs/proposed/gui_vocabulary.md): with a
         --  backend selected, the "When I run" of a GUI scenario
         --  spawns the application through the backend, which owns
         --  the accessibility environment setup and the pid
         --  correlation, instead of the CLI pump capture
         declare
            Cmd : constant String := To_String (Step.Data.Object_String);
         begin
            BBT.Backends.Launch (Cmd);
         exception
            when E : BBT.Backends.No_Backend_Available =>
               Put_Step_Result (Step      => Step,
                                Success   => False,
                                Fail_Msg  => Ada.Exceptions.Exception_Message (E),
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
               Run_Error := True;
               Set_End_Time (Step);
               return;
         end;

         Set_End_Time (Step);
         return;
      end if;

      --  A scope clause restricts every lookup of the step: the
      --  backend resolves the container, and the step reads or drives
      --  the widget found inside it
      if Step.Data.GUI_Scope_Name /= Null_Unbounded_String then
         BBT.Backends.Set_Scope
           (To_String (Step.Data.GUI_Scope_Role),
            To_String (Step.Data.GUI_Scope_Name));
      end if;

      case Step.Data.Action is
         when Run_Cmd | Run_Shell_Cmd =>
            Created_File_List.Add (Output);
            if Error_Output_Name /= "" then
               Created_File_List.Add (Error_Output);
            end if;
            Run_Cmd (Step                       => Step,
                     Cmd                        => To_String (Step.Data.Object_String),
                     Output_Name                => Output,
                     Expected_Result            => Not_Specified,
                     Verbosity                  => Verbosity,
                     Spawn_OK                   => Spawn_OK,
                     Return_Code                => Return_Code,
                     Error_Output_Name          => Error_Output_Name,
                     Interactive_Input_Expected => Interactive_Scenario,
                     Through_Shell              => Step.Data.Action = Run_Shell_Cmd);
            Run_Error := not (Spawn_OK);

         when Run_Without_Error | Run_Shell_Without_Error =>
            Created_File_List.Add (Output);
            if Error_Output_Name /= "" then
               Created_File_List.Add (Error_Output);
            end if;
            Run_Cmd (Step                       => Step,
                     Cmd                        => To_String (Step.Data.Object_String),
                     Output_Name                => Output,
                     Expected_Result            => Success,
                     Verbosity                  => Verbosity,
                     Spawn_OK                   => Spawn_OK,
                     Return_Code                => Return_Code,
                     Error_Output_Name          => Error_Output_Name,
                     Interactive_Input_Expected => Interactive_Scenario,
                     Through_Shell              =>
                       Step.Data.Action = Run_Shell_Without_Error);
            Run_Error := not (Spawn_OK);

         when Run_With_Error =>
            Created_File_List.Add (Output);
            if Error_Output_Name /= "" then
               Created_File_List.Add (Error_Output);
            end if;
            Run_Cmd (Step                       => Step,
                     Cmd                        => To_String (Step.Data.Subject_String),
                     Output_Name                => Output,
                     Expected_Result            => Failure,
                     Verbosity                  => Verbosity,
                     Spawn_OK                   => Spawn_OK,
                     Return_Code                => Return_Code,
                     Error_Output_Name          => Error_Output_Name,
                     Interactive_Input_Expected => Interactive_Scenario);
            Run_Error := not (Spawn_OK);

         when Type_Text =>
            Send_Input (Step           => Step,
                        With_Newline   => False,
                        Verbosity      => Verbosity,
                        OK             => Spawn_OK);
            Run_Error := not (Spawn_OK);

         when Enter_Text =>
            Send_Input (Step           => Step,
                        With_Newline   => True,
                        Verbosity      => Verbosity,
                        OK             => Spawn_OK);
            Run_Error := not (Spawn_OK);


         when Error_Return_Code =>
            --  The negated form ("I get no error") inverts the check
            if Step.Data.Negated then
               Return_No_Error (Last_Exit_Code, Step, Verbosity);
            else
               Return_Error (Last_Exit_Code, Step, Verbosity);
            end if;

         when Output_Is =>
            Output_Is (Output_Since_Input (Get_Text (Output)),
                       Step, Verbosity);

         when Output_Not_Empty =>
            Output_Not_Empty
              (Output_Since_Input (Get_Text (Output)), Step, Verbosity);

         when Output_Contains =>
            Output_Contains (Output_Since_Input (Get_Text (Output)),
                             Step, Verbosity);

         when Output_Matches =>
            Output_Matches
              (Output_Since_Input (Get_Text (Output)), Step, Verbosity);

         when GUI_Window_Appears =>
            --  Bounded poll: OK when the expected window shows up
            if BBT.Backends.Window_Appears
                 (To_String (Step.Data.GUI_Access_Name))
            then
               Put_Step_Result (Step      => Step,
                                Success   => True,
                                Fail_Msg  => "",
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
            else
               Put_Step_Result
                 (Step      => Step,
                  Success   => False,
                  Fail_Msg  => "no window appears (expected title: """
                            & """" & To_String (Step.Data.GUI_Access_Name)
                            & """)",
                  Loc       => Step.Location,
                  Verbosity => Verbosity);
               Run_Error := True;
            end if;

         when GUI_Window_Contains =>
            --  The check inverts with the step polarity
            --  ("does not contain" sees the negation set as the
            --  step polarity, cf. Negatable)
            if BBT.Backends.Window_Contains
                 (To_String (Step.Data.GUI_Access_Name))
                 xor Step.Data.Negated
            then
               Put_Step_Result (Step      => Step,
                                Success   => True,
                                Fail_Msg  => "",
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
            else
               Put_Step_Result
                 (Step      => Step,
                  Success   => False,
                  Fail_Msg  => "the window does not contain "
                            & """" & To_String (Step.Data.GUI_Access_Name) & """",
                  Loc       => Step.Location,
                  Verbosity => Verbosity);
               Run_Error := True;
            end if;

         when GUI_Widget_Exists =>
            --  The check inverts with the step polarity: "there is no
            --  `role` named `name`" is the absence check, what a
            --  scenario states once a dialog is dismissed
            if BBT.Backends.Widget_Named
                 (To_String (Step.Data.GUI_Role),
                  To_String (Step.Data.GUI_Access_Name))
                 xor Step.Data.Negated
            then
               Put_Step_Result (Step      => Step,
                                Success   => True,
                                Fail_Msg  => "",
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
            else
               Put_Step_Result
                 (Step      => Step,
                  Success   => False,
                  Fail_Msg  => (if Step.Data.Negated
                                then "the "
                                  & To_String (Step.Data.GUI_Role)
                                  & " """
                                  & To_String (Step.Data.GUI_Access_Name)
                                  & """ is still there"
                                else "no "
                                  & To_String (Step.Data.GUI_Role)
                                  & " named """
                                  & To_String (Step.Data.GUI_Access_Name)
                                  & """"),
                  Loc       => Step.Location,
                  Verbosity => Verbosity);
               Run_Error := True;
            end if;

         when GUI_Widget_State =>
            --  The check inverts with the step polarity, like the CLI
            --  comparisons: "is not enabled" expects the other state.
            --  Each state word has its own backend predicate, all of
            --  them read as "is the widget in that state".
            declare
               Role     : constant String :=
                            To_String (Step.Data.GUI_Role);
               Name     : constant String :=
                            To_String (Step.Data.GUI_Access_Name);
               Expected : constant Boolean :=
                 (case Step.Data.GUI_Widget_State is
                     when GUI_Enabled | GUI_Any => True,
                     when GUI_Disabled          => False,
                     when GUI_Selected          => True,
                     when GUI_Checked           => True);
               Observed : constant Boolean :=
                 (case Step.Data.GUI_Widget_State is
                     when GUI_Selected =>
                        BBT.Backends.Widget_Selected (Role, Name),
                     when GUI_Checked =>
                        BBT.Backends.Widget_Checked (Role, Name),
                     when others =>
                        BBT.Backends.Widget_Enabled (Role, Name));
               State_Name : constant String :=
                 (case Step.Data.GUI_Widget_State is
                     when GUI_Selected => "selected",
                     when GUI_Checked  => "checked",
                     when GUI_Disabled => "disabled",
                     when others       => "enabled");
            begin
               if (Observed = Expected) xor Step.Data.Negated then
                  Put_Step_Result (Step      => Step,
                                   Success   => True,
                                   Fail_Msg  => "",
                                   Loc       => Step.Location,
                                   Verbosity => Verbosity);
               else
                  Put_Step_Result
                    (Step      => Step,
                     Success   => False,
                     Fail_Msg  => Role & " " & """" & Name
                                  & """" & " is not "
                                  & State_Name,
                     Loc       => Step.Location,
                     Verbosity => Verbosity);
                  Run_Error := True;
               end if;
            end;

         when GUI_Widget_Contains =>
            --  The named widget subtree's rendered text: the check
            --  inverts with the step polarity ("does not contain")
            if BBT.Backends.Widget_Contains
                 (To_String (Step.Data.GUI_Role),
                  To_String (Step.Data.GUI_Access_Name),
                  To_String (Step.Data.GUI_Widget_Text))
                 xor Step.Data.Negated
            then
               Put_Step_Result (Step      => Step,
                                Success   => True,
                                Fail_Msg  => "",
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
            else
               Put_Step_Result
                 (Step      => Step,
                  Success   => False,
                  Fail_Msg  => "the "
                            & To_String (Step.Data.GUI_Role)
                            & " """ & To_String (Step.Data.GUI_Access_Name)
                            & """ "
                            & (if Step.Data.Negated
                               then "contains"
                               else "does not contain")
                            & " """ & To_String (Step.Data.GUI_Widget_Text)
                            & """",
                  Loc       => Step.Location,
                  Verbosity => Verbosity);
               Run_Error := True;
            end if;

         when GUI_Widget_Contains_Widget =>
            --  The named container holds the named widget: the
            --  composition step's region-scoped lookup, which is what
            --  tells two channels' same-named controls apart. The
            --  check inverts with the step polarity
            if BBT.Backends.Widget_Contains_Widget
                 (To_String (Step.Data.GUI_Contains_Role),
                  To_String (Step.Data.GUI_Contains_Name),
                  To_String (Step.Data.GUI_Role),
                  To_String (Step.Data.GUI_Access_Name))
                 xor Step.Data.Negated
            then
               Put_Step_Result (Step      => Step,
                                Success   => True,
                                Fail_Msg  => "",
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
            else
               Put_Step_Result
                 (Step      => Step,
                  Success   => False,
                  Fail_Msg  => "the "
                            & To_String (Step.Data.GUI_Contains_Role)
                            & " """ & To_String (Step.Data.GUI_Contains_Name)
                            & """ "
                            & (if Step.Data.Negated
                               then "holds"
                               else "does not hold")
                            & " the "
                            & To_String (Step.Data.GUI_Role)
                            & " """ & To_String (Step.Data.GUI_Access_Name)
                            & """",
                  Loc       => Step.Location,
                  Verbosity => Verbosity);
               Run_Error := True;
            end if;

         when GUI_Widget_Empty =>
            --  The emptiness of the role's own terms (G080): no text
            --  for a field, no item for a list; the check inverts
            --  with the step polarity
            begin
               if BBT.Backends.Widget_Is_Empty
                    (To_String (Step.Data.GUI_Role),
                     To_String (Step.Data.GUI_Access_Name))
                    xor Step.Data.Negated
               then
                  Put_Step_Result (Step      => Step,
                                   Success   => True,
                                   Fail_Msg  => "",
                                   Loc       => Step.Location,
                                   Verbosity => Verbosity);
               else
                  Put_Step_Result
                    (Step      => Step,
                     Success   => False,
                     Fail_Msg  => "the "
                               & To_String (Step.Data.GUI_Role)
                               & " """ & To_String (Step.Data.GUI_Access_Name)
                               & """ is"
                               & (if Step.Data.Negated then "" else " not")
                               & " empty",
                     Loc       => Step.Location,
                     Verbosity => Verbosity);
                  Run_Error := True;
               end if;
            exception
               when E : BBT.Backends.No_Backend_Available =>
                  Put_Step_Result (Step      => Step,
                                   Success   => False,
                                   Fail_Msg  =>
                                     Ada.Exceptions.Exception_Message (E),
                                   Loc       => Step.Location,
                                   Verbosity => Verbosity);
                  Run_Error := True;
            end;

         when GUI_Widget_Item_Count =>
            --  The named container holds the expected number of
            --  children (the "`To do` list has `3` items" step,
            --  G080); the check inverts with the step polarity
            declare
               Expected : constant Natural :=
                            Natural'Value
                              (To_String (Step.Data.GUI_Widget_Text));
               Found    : constant Natural :=
                            BBT.Backends.Widget_Item_Count
                              (To_String (Step.Data.GUI_Role),
                               To_String (Step.Data.GUI_Access_Name));
            begin
               if (Found = Expected) xor Step.Data.Negated then
                  Put_Step_Result (Step      => Step,
                                   Success   => True,
                                   Fail_Msg  => "",
                                   Loc       => Step.Location,
                                   Verbosity => Verbosity);
               else
                  Put_Step_Result
                    (Step      => Step,
                     Success   => False,
                     Fail_Msg  => "the "
                                  & To_String (Step.Data.GUI_Role)
                                  & " """ & To_String (Step.Data.GUI_Access_Name)
                                  & """ has "
                                  & (if Step.Data.Negated
                                     then "" else " not")
                                  & Found'Image
                                  & (if Found = 1 then " item" else " items")
                                  & " (expected"
                                  & (if Step.Data.Negated then " not" else "")
                                  & Expected'Image & ")",
                     Loc       => Step.Location,
                     Verbosity => Verbosity);
                  Run_Error := True;
               end if;
            end;

         when GUI_Type_Into =>
            --  A semantic value set through the backend's editable
            --  text interface: no injected key, no validation (the
            --  validation is the following semantic press, when the
            --  application asks for one)
            begin
               if BBT.Backends.Type_Into
                    (To_String (Step.Data.GUI_Role),
                     To_String (Step.Data.GUI_Access_Name),
                     Entry_Text (Step))
               then
                  Put_Step_Result (Step      => Step,
                                   Success   => True,
                                   Fail_Msg  => "",
                                   Loc       => Step.Location,
                                   Verbosity => Verbosity);
               else
                  Put_Step_Result
                    (Step      => Step,
                     Success   => False,
                     Fail_Msg  => "no GUI backend available"
                                & " (select one with --backend=<kind>)",
                     Loc       => Step.Location,
                     Verbosity => Verbosity);
                  Run_Error := True;
               end if;
            exception
               when E : BBT.Backends.No_Backend_Available =>
                  Put_Step_Result (Step      => Step,
                                   Success   => False,
                                   Fail_Msg  =>
                                     Ada.Exceptions.Exception_Message (E),
                                   Loc       => Step.Location,
                                   Verbosity => Verbosity);
                  Run_Error := True;
            end;

         when GUI_Enter_Into =>
            --  The G035 value set, then the field commit: the Enter
            --  key of a real user, injected since the entries' AT-SPI
            --  activate action is a silent no-op on GTK 4
            begin
               if BBT.Backends.Enter_Into
                    (To_String (Step.Data.GUI_Role),
                     To_String (Step.Data.GUI_Access_Name),
                     Entry_Text (Step))
               then
                  Put_Step_Result (Step      => Step,
                                   Success   => True,
                                   Fail_Msg  => "",
                                   Loc       => Step.Location,
                                   Verbosity => Verbosity);
               else
                  Put_Step_Result
                    (Step      => Step,
                     Success   => False,
                     Fail_Msg  => "no GUI backend available"
                                & " (select one with --backend=<kind>)",
                     Loc       => Step.Location,
                     Verbosity => Verbosity);
                  Run_Error := True;
               end if;
            exception
               when E : BBT.Backends.No_Backend_Available =>
                  Put_Step_Result (Step      => Step,
                                   Success   => False,
                                   Fail_Msg  =>
                                     Ada.Exceptions.Exception_Message (E),
                                   Loc       => Step.Location,
                                   Verbosity => Verbosity);
                  Run_Error := True;
            end;

         when GUI_Set_Value =>
            --  The G085 semantic value set on a valued widget: the
            --  backend's Value interface set (AT-SPI), never an
            --  injected drag or key sequence
            begin
               BBT.Backends.Set_Value
                 (To_String (Step.Data.GUI_Role),
                  To_String (Step.Data.GUI_Access_Name),
                  To_String (Step.Data.GUI_Widget_Text));
               Put_Step_Result (Step      => Step,
                                Success   => True,
                                Fail_Msg  => "",
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
            exception
               when E : BBT.Backends.No_Backend_Available =>
                  Put_Step_Result (Step      => Step,
                                   Success   => False,
                                   Fail_Msg  =>
                                     Ada.Exceptions.Exception_Message (E),
                                   Loc       => Step.Location,
                                   Verbosity => Verbosity);
                  Run_Error := True;
            end;

         when GUI_Increment_Widget =>
            --  The G090 spinbutton step: one step of the widget's own
            --  arithmetic, the intent stated, the widget owning the
            --  value
            if BBT.Backends.Increment_Widget
                 (To_String (Step.Data.GUI_Role),
                  To_String (Step.Data.GUI_Access_Name))
            then
               Put_Step_Result (Step      => Step,
                                Success   => True,
                                Fail_Msg  => "",
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
            else
               Put_Step_Result
                 (Step      => Step,
                  Success   => False,
                  Fail_Msg  => "cannot increment "
                             & To_String (Step.Data.GUI_Role) & " """
                             & To_String (Step.Data.GUI_Access_Name) & """"
                             & " (no valued widget of that name, cf. G090)",
                  Loc       => Step.Location,
                  Verbosity => Verbosity);
               Run_Error := True;
            end if;

         when GUI_Decrement_Widget =>
            --  The symmetric decrement of G090: same feature number,
            --  symmetric wording, one step backward
            if BBT.Backends.Decrement_Widget
                 (To_String (Step.Data.GUI_Role),
                  To_String (Step.Data.GUI_Access_Name))
            then
               Put_Step_Result (Step      => Step,
                                Success   => True,
                                Fail_Msg  => "",
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
            else
               Put_Step_Result
                 (Step      => Step,
                  Success   => False,
                  Fail_Msg  => "cannot decrement "
                             & To_String (Step.Data.GUI_Role) & " """
                             & To_String (Step.Data.GUI_Access_Name) & """"
                             & " (no valued widget of that name, cf. G090)",
                  Loc       => Step.Location,
                  Verbosity => Verbosity);
               Run_Error := True;
            end if;

         when GUI_Press_Widget =>
            if BBT.Backends.Press_Widget
                 (To_String (Step.Data.GUI_Role),
                  To_String (Step.Data.GUI_Access_Name))
            then
               Put_Step_Result (Step      => Step,
                                Success   => True,
                                Fail_Msg  => "",
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
            else
               Put_Step_Result
                 (Step      => Step,
                  Success   => False,
                  Fail_Msg  => "cannot press " & To_String (Step.Data.GUI_Role)
                            & " """ & To_String (Step.Data.GUI_Access_Name)
                            & """",
                  Loc       => Step.Location,
                  Verbosity => Verbosity);
               Run_Error := True;
            end if;

         when GUI_Close_Window =>
            --  The G095 window close: the accessibility close action
            --  of the window (graceful, the application's own close
            --  path), closing the application with it when its main
            --  loop ends with its windows; the process-level close
            --  is the backend fallback
            if BBT.Backends.Close_Window
                 (To_String (Step.Data.GUI_Access_Name))
            then
               Put_Step_Result (Step      => Step,
                                Success   => True,
                                Fail_Msg  => "",
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
            else
               Put_Step_Result
                 (Step      => Step,
                  Success   => False,
                  Fail_Msg  => "cannot close the window"
                            & " " & To_String (Step.Data.GUI_Access_Name)
                            & " (no such window of the launched"
                            & " application, or the close did not"
                            & " happen within the deadline, cf. G095)",
                  Loc       => Step.Location,
                  Verbosity => Verbosity);
               Run_Error := True;
            end if;
         when GUI_Focus_On =>
            --  The G030 focus assertion: the named widget is the one
            --  that holds the keyboard focus; the check inverts
            --  with the step polarity
            begin
               if BBT.Backends.Focused_Widget_Is
                    (To_String (Step.Data.GUI_Role),
                     To_String (Step.Data.GUI_Access_Name))
                    xor Step.Data.Negated
               then
                  Put_Step_Result (Step      => Step,
                                   Success   => True,
                                   Fail_Msg  => "",
                                   Loc       => Step.Location,
                                   Verbosity => Verbosity);
               else
                  Put_Step_Result
                    (Step      => Step,
                     Success   => False,
                     Fail_Msg  => "the focus is not on the "
                                & To_String (Step.Data.GUI_Role)
                                & " """ & To_String (Step.Data.GUI_Access_Name)
                                & """",
                     Loc       => Step.Location,
                     Verbosity => Verbosity);
                  Run_Error := True;
               end if;
            exception
               when E : BBT.Backends.No_Backend_Available =>
                  Put_Step_Result
                    (Step      => Step,
                     Success   => False,
                     Fail_Msg  => Ada.Exceptions.Exception_Message (E),
                     Loc       => Step.Location,
                     Verbosity => Verbosity);
                  Run_Error := True;
            end;

         when GUI_Press_Key =>
            --  The G060/G105 keyboard input: the key name or
            --  combination is the payload (GUI_Widget_Text); a
            --  real key event, the application reacting the way it
            --  reacts to its user's keys
            begin
               BBT.Backends.Press_Key
                 (To_String (Step.Data.GUI_Widget_Text));
               Put_Step_Result (Step      => Step,
                                Success   => True,
                                Fail_Msg  => "",
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
            exception
               when E : BBT.Backends.No_Backend_Available =>
                  Put_Step_Result
                    (Step      => Step,
                     Success   => False,
                     Fail_Msg  => Ada.Exceptions.Exception_Message (E),
                     Loc       => Step.Location,
                     Verbosity => Verbosity);
                  Run_Error := True;
            end;

         when GUI_Dialog_Appears =>
            --  The G025 bounded wait: Widget_Named already polls
            --  within the backend's own deadline, so the dialog
            --  name is the only payload
            if BBT.Backends.Widget_Named
                 ("dialog", To_String (Step.Data.GUI_Access_Name))
            then
               Put_Step_Result (Step      => Step,
                                Success   => True,
                                Fail_Msg  => "",
                                Loc       => Step.Location,
                                Verbosity => Verbosity);
            else
               Put_Step_Result
                 (Step      => Step,
                  Success   => False,
                  Fail_Msg  => "no dialog named "
                            & """" & To_String (Step.Data.GUI_Access_Name)
                            & """ appears (within the deadline)",
                  Loc       => Step.Location,
                  Verbosity => Verbosity);
               Run_Error := True;
            end if;

         when File_Matches =>
            File_Matches (Step, Verbosity);

         when File_Is =>
            Files_Is (Step, Verbosity);

         when File_Contains =>
            File_Contains (Step, Verbosity);

         when Check_File_Existence =>
            --  The negated form checks that the file doesn't exist, and,
            --  in a Given setup step, erases any leftover file
            if Step.Data.Negated then
               if Step.Data.Cat = Given_Step then
                  Setup_No_File (Step, Verbosity);
               else
                  Check_No_File (Subject_Or_Object_String (Step),
                                 Step, Verbosity);
               end if;
            else
               Check_File_Existence (Subject_Or_Object_String (Step),
                                     Step, Verbosity);
            end if;

         when Check_Dir_Existence =>
            if Step.Data.Negated then
               if Step.Data.Cat = Given_Step then
                  Setup_No_Dir (Step, Verbosity);
               else
                  Check_No_Dir (Subject_Or_Object_String (Step),
                                Step, Verbosity);
               end if;
            else
               Check_Dir_Existence (Subject_Or_Object_String (Step),
                                    Step, Verbosity);
            end if;

         when Create_If_None =>
            Create_If_None (Step, Verbosity);

         when Erase_And_Create =>
            Erase_And_Create (Step, Verbosity);

         when Set_Env_Var =>
            --  The negated form ("is not set") unsets the variable
            if Step.Data.Negated then
               Unset_Env_Var (Step, Verbosity);
            else
               Set_Env_Var (Step, Verbosity);
            end if;

         when Stderr_Is =>
            Output_Is (Stderr_Since_Input (Get_Text (Error_Output)),
                       Step, Verbosity);

         when Stderr_Contains =>
            Output_Contains (Stderr_Since_Input (Get_Text (Error_Output)),
                             Step, Verbosity);

         when Stderr_Not_Empty =>
            Output_Not_Empty
              (Stderr_Since_Input (Get_Text (Error_Output)),
               Step, Verbosity);

         when Exit_Code_Is =>
            Exit_Code_Is (Last_Exit_Code, Step, Verbosity);

         when None =>
            IO.Put_Error ("Unrecognized step " & Step.Data.Src_Code'Image,
                          Step.Location);
            IO.Put_Error ("Internal error, should have been identified in Validate_Step_State and Has_Syntax_Error set.",
                          Step.Location);
            IO.Put_Error ("Please report the step line and your bbt version to maintainer at https://github.com/LionelDraghi/bbt/issues",
                          Step.Location);

      end case;

      if Step.Data.GUI_Scope_Name /= Null_Unbounded_String then
         BBT.Backends.Clear_Scope;
      end if;

      Set_End_Time (Step);

   exception
      when E : others =>
         --  An exception while processing a step is a failure of
         --  the step, and thus of the scenario.
         Run_Error := True;
         Put_Exception ("while processing step "
                        & Step'Image
                        & " : " & Ada.Exceptions.Exception_Name (E) & " "
                        & Ada.Exceptions.Exception_Message (E)
                        & GNAT.Traceback.Symbolic.Symbolic_Traceback (E),
                        Step.Location);

   end Run_Step;

   -- --------------------------------------------------------------------------
   procedure Run_Scenario (Scen : in out Scenario_Type'Class) is
      Run_Error : Boolean := False;
      Verbosity : constant Verbosity_Levels :=
                    (if Scen.Is_Background then Verbose else Normal);
      Scen_Label : constant Ada.Strings.Unbounded.Unbounded_String :=
                     (if Scen.Is_Background
                      then Ada.Strings.Unbounded.Null_Unbounded_String
                      else To_Unbounded_String (+Scen.Name));
      Feature_Label : constant Ada.Strings.Unbounded.Unbounded_String :=
                        (if Scen.Is_Background
                           or else Scen.Parent = null
                           or else not Is_In_Feature (Scen)
                         --  Scenarios directly attached to a document
                         --  are parented by the document itself: no
                         --  feature to display.
                         then Ada.Strings.Unbounded.Null_Unbounded_String
                         else To_Unbounded_String (+Scen.Parent.Name));
      --  The display labels of the current scenario and its feature,
      --  empty for background scenarios: their steps are conceptually
      --  part of the parent scenario.
   begin
      Reset_Error_Counts;
      if Scen.Filtered then
         Put_Debug_Line ("  ====== Skipping filtered scen " & Scen.Name'Image);
         return;

      else
         Put_Debug_Line ("  ====== Running Scen " & Scen.Name'Image);
         Scen.Has_Run := True;

         Set_Start_Time (Scen);

         Put_Scenario_Start (Scen, Verbosity);

         Step_Processing : for Step of Scen.Step_List loop
            if Stopping_At (Next_Step) then
               Notify ((Kind     => Before_Step,
                        Location => Step.Location,
                        Failed   => False,
                        Label    => Scen_Label,
                        Feature  => Feature_Label,
                        Is_Background => Scen.Is_Background));
            end if;
            --  Before the halt: at a step stop, the highlighted line is
            --  the one about to run, debugger style.
            Halt (Next_Step);
            Status_Bar.Tick;
            Run_Step (Step      => Step,
                      Run_Error => Run_Error,
                      Verbosity => Verbosity);
            Notify ((Kind     => After_Step,
                     Location => Step.Location,
                     Failed   => Run_Error,
                     Label    => Scen_Label,
                     Feature  => Feature_Label,
                     Is_Background => Scen.Is_Background));
            if Run_Error then
               Halt_On_Error;
            end if;
            Add_Result (Success => (not Run_Error) and IO.No_Error,
                        To      => Scen);
            exit Step_Processing when IO.Some_Error and Settings.Stop_On_Error
                                       and not Controls_Execution;

         end loop Step_Processing;

         --  A deferred exit status check is part of the scenario result
         --  (cf. the design discussion D2): it is resolved at the end of
         --  the scenario, waiting if needed for the command termination.
         Wait_Deferred_Exit_Check (Verbosity);

         Put_Scenario_Result (Scen, Verbosity);
         Set_End_Time (Scen);

      end if;

      IO.New_Line (Verbosity => Verbose);

   end Run_Scenario;

   -- --------------------------------------------------------------------------
   procedure Run_Feature (F : in out Feature_Type'Class) is
   begin
      if Stopping_At (Next_Feature) then
         Notify ((Kind     => Before_Feature,
                  Location => F.Location,
                  Failed   => False,
                  Label    => Ada.Strings.Unbounded.Null_Unbounded_String,
                  Feature  => To_Unbounded_String (+F.Name),
                  Is_Background => False));
      end if;
      --  Just before the halt, so a stop at a feature boundary shows
      --  the incoming feature on the debugger's location line.

      Halt (Next_Feature);
      BBT.Writers.Put_Feature_Start (F);
      Set_Start_Time (F);

      if F.Scenario_List.Is_Empty then
         Put_Warning ("No scenario in feature " & F.Name'Image & "  ",
                      F.Location);
      else
         Run_Scenario_List (F.Scenario_List);
      end if;
      Set_End_Time (F);
   end Run_Feature;

   -- --------------------------------------------------------------------------
   procedure Run_Background (Scen : in out Scenario_Type'Class) is
   begin
      if Scen.Filtered then
         Put_Debug_Line ("  ====== Skipping background of filtered scen " & Scen.Name'Image);
         return;
      else
         -- Run background scenarios
         Run_Doc_Background     (Scen);
         Run_Feature_Background (Scen);
      end if;
   end Run_Background;

   -- --------------------------------------------------------------------------
   procedure Run_Doc_Background (Scen : in out Scenario_Type'Class) is
   -- Run background scenario at document level, if any
      Doc : constant Document_Type := Parent_Doc (Scen).all;
   begin
      if Has_Background (Doc) then
         if Doc.Background.Filtered then
            Put_Debug_Line
              ("  Skipping filtered document Background """ & (+Doc.Background.Name)
               & """  ", IO.No_Location);
         else
            Put_Debug_Line
              ("  Running document Background """ & (+Doc.Background.Name)
               & """  ", IO.No_Location);
            Run_Scenario (Doc.Background.all);
            Move_Results (From_Scen => Doc.Background.all,
                          To_Scen   => Scen);
         end if;
      end if;
   end Run_Doc_Background;

   -- --------------------------------------------------------------------------
   procedure Run_Feature_Background (Scen : in out Scenario_Type'Class) is
   -- Run background scenario at feature level, if any
   begin
      if Is_In_Feature (Scen) and then Has_Background (Scen.Parent.all)
      then
         declare
            Feat : constant Feature_Type := Feature_Type (Scen.Parent.all);
         begin
            if Scen.Parent.Filtered then
               Put_Debug_Line
                 ("  Skipping filtered feature Background """ &
                  (+Feat.Background.Name) &
                    """  ", IO.No_Location);
            else
               Put_Debug_Line
                 ("  Running feature Background """ & (+Feat.Background.Name) &
                    """  ", IO.No_Location);
               Run_Scenario (Feat.Background.all);
               Move_Results (From_Scen => Feat.Background.all, To_Scen => Scen);
            end if;
         end;
      end if;
   end Run_Feature_Background;

   -- --------------------------------------------------------------------------
   procedure Run_Scenario_List (L : in out Scenario_Lists.Vector) is
   begin
      for Scen of L loop
         if not Scen.Is_Background then
            if Stopping_At (Next_Scenario) then
               Notify ((Kind     => Before_Scenario,
                        Location => Scen.Location,
                        Failed   => False,
                        Label    => To_Unbounded_String (+Scen.Name),
                        Feature  => (if Is_In_Feature (Scen)
                                     then To_Unbounded_String (+Scen.Parent.Name)
                                     else Ada.Strings.Unbounded.Null_Unbounded_String),
                        Is_Background => False));
            end if;
            --  Before the halt: at a scenario boundary stop, the
            --  location line already shows the incoming scenario.
         end if;
         Halt (Next_Scenario);
         Set_Scenario_Deadline;
         --  The timeout budget covers the scenario and its backgrounds
         --  (cf. the design discussion D6), not the cleanup.
         Run_Background (Scen);
         Run_Scenario (Scen);
         Status_Bar.Next_Scenario
           ((case Model.Scenarios.Result (Scen) is
              when Model.Failed     => Status_Bar.Failed,
              when Model.Successful => Status_Bar.OK,
              when Model.Not_Run |
                   Model.Empty      => Status_Bar.Skipped));
         --  Filtered scenarios are skipped by Run_Background and
         --  Run_Scenario, but are still counted by the progress bar,
         --  as they are by the final counters (Not Run).
         Restore_Environment;
         Reset_Interactive_State;
         --  No backend shutdown here: the launched application is the
         --  document's, not the scenario's — it survives the scenario
         --  boundaries of its document, closed by an explicit window
         --  close step (G095), by the next launch, or by the
         --  end-of-run shutdown. Killing it here would force every
         --  acting scenario to launch and accessibility-register its
         --  own application anew.
         -- Variables set in the scenario or its backgrounds apply to that
         -- scenario only.
         exit when IO.Some_Error and not Settings.Keep_Going
                    and not Controls_Execution;
      end loop;
   end Run_Scenario_List;

   -- --------------------------------------------------------------------------
   procedure Run_Doc (Doc : in out Document_Type'Class)  is
      use File_Utilities;
      --  File_Count : constant Natural :=
      --                 Natural (Tests.Builder.The_Tests_List.Length);
      -- package CVer is new GNAT.Compiler_Version;
      -- package CVer is new GNAT.Compiler_Version;

   begin
      if Doc.Filtered then
         Put_Debug_Line
           ("  Skipping filtered doc '" & (+Doc.Name) &
              "'  ", IO.No_Location);
         return;
      end if;

      Set_Start_Time (Doc);

      if Stopping_At (Next_File) then
         Notify ((Kind     => Before_File,
                  Location => Doc.Location,
                  Failed   => False,
                  Label    => To_Unbounded_String (+Doc.Name),
                  Feature  => Ada.Strings.Unbounded.Null_Unbounded_String,
                  Is_Background => False));
      end if;
      --  Source the debugger with the incoming file before stopping:
      --  pausing at a file boundary changes the page content.

      Halt (Next_File);

      if Settings.Full_Cleanup then
         --  Snapshot of the exec dir before any file of this document
         --  run is created: the reference state for the full cleanup
         Created_File_List.Take_Snapshot;
      end if;

      declare
         Path_To_Scen  : constant String
           := Short_Path (From_Dir => Settings.Index_Dir,
                          To_File  => (+Doc.Name));
      begin
         Put_Document_Start (Doc);

         Status_Bar.Set_Current_File (Path_To_Scen);

         if Doc.Scenario_List.Is_Empty and then Doc.Feature_List.Is_Empty
         then
            Put_Warning ("No scenario in document " & Doc.Name'Image & "  ",
                         Doc.Location);
         end if;

         -- Run scenarios directly attached to the document
         -- (that is not in a Feature)
         Run_Scenario_List (Doc.Scenario_List);
         if IO.Some_Error and Settings.Stop_On_Error
                            and not Controls_Execution
         then
            Set_End_Time (Doc);
            return;
         end if;

         for F of Doc.Feature_List loop
            -- Then run scenarios attached to each Feature
            Run_Feature (F);
            if IO.Some_Error and Settings.Stop_On_Error
                               and not Controls_Execution
            then
               Set_End_Time (Doc);
               return;
            end if;

         end loop;

      end;

      Set_End_Time (Doc);

      Created_File_List.Delete_All;
      -- All files and dir created during bbt run of this document
      -- are removed if -c | --cleanup option was used.
      -- Files are not removed when something goes wrong to ease debugging.

      if Settings.Full_Cleanup then
         --  The full cleanup extends the cleanup to everything that
         --  appeared since the snapshot, whatever created it
         Created_File_List.Delete_New_Entries
           (Confirm => Actions.File_Operations.Confirm'Access);
      end if;

   exception
      when E : others =>
         Put_Exception (Ada.Exceptions.Exception_Message (E)
                        & GNAT.Traceback.Symbolic.Symbolic_Traceback (E));
         Put_Debug_Line
           ("  exception in Run_Doc (" & (+Doc.Name) & ") ",
            IO.No_Location);
   end Run_Doc;

   -- --------------------------------------------------------------------------
   procedure Run_All is
      Scenario_Count : Natural := 0;

   begin
      -- First, let's move to a different exec dir, if any
      Ada.Directories.Set_Directory (Settings.Exec_Dir);

      Notify ((Kind     => Execution_Started,
               Failed   => False,
               Location => No_Location,
               Label    => Ada.Strings.Unbounded.Null_Unbounded_String,
               Feature  => Ada.Strings.Unbounded.Null_Unbounded_String,
               Is_Background => False));

      if not Ada.Directories.Exists (Settings.Tmp_Dir) then
         Created_File_List.Add (Settings.Tmp_Dir);
         Ada.Directories.Create_Path (Settings.Tmp_Dir);
      end if;

      --  The progress counter counts scenarios as the final counters do:
      --  backgrounds are excluded, as their results are folded into each
      --  scenario, and filtered scenarios are included, as they are
      --  visited, and end up Not Run.
      for D of Doc_List.all loop
         if not D.Filtered then
            Scenario_Count := @ + Natural (D.Scenario_List.Length);
            for F of D.Feature_List loop
               Scenario_Count := @ + Natural (F.Scenario_List.Length);
            end loop;
         end if;
      end loop;
      Status_Bar.Initialize_Progress_Bar (Scenario_Count);

      --  Put_Line ("Time: " & Ada.Calendar.Formatting.Image
      -- -- or BBT.IO.Image??
      --            (Date                  => Ada.Calendar.Clock,
      --             Include_Time_Fraction => True));
      -- Put_Line ("GNAT version: " & CVer.Version);

      -- let's run the test
      for D of Doc_List.all loop
         Run_Doc (D);

         if IO.Some_Error and Settings.Stop_On_Error
                            and not Controls_Execution
         then
            exit;
         end if;

      end loop;

      Notify ((Kind     => Execution_Finished,
               Failed   => False,
               Location => No_Location,
               Label    => Ada.Strings.Unbounded.Null_Unbounded_String,
               Feature  => Ada.Strings.Unbounded.Null_Unbounded_String,
               Is_Background => False));

      BBT.Backends.Shutdown;

   end Run_All;

end BBT.Tests.Runner;
