-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2024, Lionel Draghi
-- -----------------------------------------------------------------------------

with Ada.Containers.Indefinite_Vectors,
     Ada.Directories,
     Ada.Strings.Text_Buffers;

limited with BBT.Model.Scenarios;

package BBT.Model.Steps is

-- --------------------------------------------------------------------------
   type Extended_Step_Categories is
     (Unknown,
      Given_Step, -- Precond
      When_Step,  -- Action
      Then_Step); -- Checks
   subtype Step_Categories is Extended_Step_Categories range
     Extended_Step_Categories'Succ (Unknown) ..
     Extended_Step_Categories'Last;

   --  Every check action is declared in its positive form; the negated
   --  forms ("no", "not", "does not"...) are not part of the grammar:
   --  they set the step Negated flag below, and the check procedures
   --  invert their result accordingly (cf. Negatable in
   --  BBT.Scenarios.Steps for the list of negatable actions).
   type Actions is (None,
                    -- Setup actions
                    Check_File_Existence,
                    -- negated: Given, erase the file if needed;
                    --          Then, check that the file doesn't exist
                    Check_Dir_Existence,
                    -- negated: same, for directories
                    Erase_And_Create,
                    Create_If_None,
                    Set_Env_Var,
                    -- negated: unset the environment variable
                    -- Run actions
                    Run_Cmd,
                    Run_Without_Error,
                    Run_With_Error,
                    Run_Shell_Cmd,
                    Run_Shell_Without_Error,
                    -- Interactive input actions
                    Type_Text,
                    Enter_Text,
                    -- Check actions
                    Error_Return_Code,
                    -- negated: no error return code
                    Output_Is,
                    -- negated: output is different from expected
                    Output_Not_Empty,
                    -- negated: empty output
                    Output_Contains,
                    -- negated: output does not contain expected
                    Output_Matches,
                    -- negated: output does not match expected
                    File_Is,
                    -- negated: file content is different from expected
                    File_Contains,
                    -- negated: file does not contain expected
                    File_Matches,
                    -- negated: file does not match expected
                    Stderr_Is,
                    -- negated: error output is different from expected
                    Stderr_Contains,
                    -- negated: error output does not contain expected
                    Stderr_Not_Empty,
                    -- negated: empty error output
                    Exit_Code_Is,
                    -- negated: exit code different from expected
                    -- GUI actions (cf. docs/proposed/gui_vocabulary.md),
                    -- all of them resolving through the selected backend
                    GUI_Window_Appears,
                    GUI_Window_Contains,
                    GUI_Widget_Exists,
                    -- negated: no widget of that role and name
                    GUI_Focus_On,
                    --  the focus is on the named widget (G030): the
                    --  widget named by GUI_Access_Name, of role
                    --  GUI_Role, is the one that holds the keyboard
                    --  focus
                    GUI_Widget_State,
                    -- the named widget is enabled, disabled or selected,
                    -- the expected state carried by GUI_Widget_State;
                    -- negated: widget in the other state
                    GUI_Widget_Contains,
                    -- negated: the widget subtree does not contain the
                    -- expected text
                    GUI_Widget_Empty,
                    -- negated: the widget holds at least one child
                    GUI_Widget_Contains_Widget,
                    --  the named container holds the named widget: the
                    --  region-scoped lookup of the composition step
                    --  ("the `Bass` region contains the `Volume` slider").
                    --  The container is GUI_Contains_Role and
                    --  GUI_Contains_Name, the contained widget GUI_Role
                    --  and GUI_Access_Name; negated: the container does
                    --  not hold it
                    GUI_Widget_Item_Count,
                    -- the named container holds the given number of
                    -- children (the "`To do` list has `3` items" step,
                    -- G080), the count carried by GUI_Widget_Text;
                    -- negated: the count differs
                    GUI_Type_Into,
                    -- input into the named textbox: set the field
                    -- value (ARIA accessible value / AT-SPI
                    -- EditableText), and does not validate it: the
                    -- validation is a semantic press on an application
                    -- action (cf. GUI_Press_Widget), not an injected
                    -- Enter
                    GUI_Press_Widget,
                    -- semantic activation of the named widget (the
                    -- first AT-SPI action, not injected input)
                    GUI_Enter_Into,
                    --  input into the named textbox, then validation:
                    --  the value set of GUI_Type_Into, followed by the
                    --  field commit (the Enter key). The commit is a
                    --  synthesized key press, not an AT-SPI action:
                    --  the entries' activate action is a silent no-op
                    --  on GTK 4 (cf. G035)
                    GUI_Set_Value,
                    --  semantic value set on a named valued widget (a
                    --  slider, a spinbutton): the value carried by
                    --  GUI_Entry_Text, the widget named by
                    --  GUI_Access_Name. The set step of G085, not an
                    --  injected drag: whatever the toolkit does when
                    --  its user moves the control is the toolkit's
                    --  own reaction to the value change
                    GUI_Increment_Widget,
                    --  semantic increment of a named spinbutton (the
                    --  G090 step): one step of the widget's own
                    --  arithmetic — its step size on its adjustment —
                    --  never an absolute value set. The widget owns
                    --  the stepping: the scenario states the intent,
                    --  the value-changed emission is its reaction
                    GUI_Decrement_Widget,
                    --  the symmetric decrement of G090: same feature
                    --  number, symmetric wording, one step backward
                    GUI_Press_Key,
                    --  keyboard input on the focused widget (G060,
                    --  G105): the key name or key combination carried
                    --  by GUI_Widget_Text ("Escape", "F10",
                    --  "Ctrl+S"). A system-input tier action: the
                    --  backend sends real key events, the application
                    --  reacts the way it reacts to its user
                    GUI_Dialog_Appears,
                    --  the named dialog eventually appears (G025): the
                    --  dialog named by GUI_Access_Name, awaited within
                    --  the bounded harness deadline
                    GUI_Close_Window);
                    --  close the named window, or the application's
                    --  only window when no name is given: the
                    --  accessibility close action of the window (the
                    --  window.close AT-SPI action on GTK 4), not a
                    --  process kill (G095)

   Some_Gui_Steps : Boolean := False;
   --  Set when a step of the GUI vocabulary is processed (cf.
   --  BBT.Scenarios.Steps): BBT.Main fails at analysis time, before
   --  any scenario runs, when GUI steps are present and no backend was
   --  selected with --backend=<kind>
   --  (cf. docs/dev/design_discussions.md (D16)).

   type Step_Type;
   type Step_Maybe is access all Step_Type;

   --  --------------------------------------------------------------------------
   --  GUI step payload, used only by the GUI actions (cf.
   --  docs/proposed/gui_vocabulary.md). Kept in the shared Step_Data
   --  record - no variant type: the fields stay empty for CLI steps.
   --  GUI_Role and GUI_Access_Name are free strings; freezing the MVP
   --  role set is still an open question of the proposal.
   type GUI_Widget_States is
     (GUI_Any,
      GUI_Enabled,
      GUI_Disabled,
      GUI_Selected,
      GUI_Checked);
   --  GUI_Selected is the selected state of G045, the one a choice
   --  list item carries: the same step form as enabled/disabled, on
   --  the widgets that have a selection (an `option`, a row).
   --  GUI_Checked is the checked state of a `checkbox`, grounded on the
   --  ARIA aria-checked property (AT-SPI: STATE_CHECKED).

   --  -------------------------------------------------------------------------
   --  A step may include multiple commands with the syntax
   --  "-When I run "cmd1" or "cmd2" or "cmd3" ..."
   package Cmd_Lists is new Ada.Containers.Indefinite_Vectors
     (Positive, String);
   subtype Cmd_List is Cmd_Lists.Vector;
   Empty_Cmd_List : Cmd_Lists.Vector := Cmd_Lists.Empty_Vector;

   function Filtered_By_Default return Boolean is (Settings.Selection_Mode);
   -- If in Selection mode, then items are filtered by default, and selected
   -- items should be provided with --select.
   -- If in normal mode, nothing is filtered by default, and filtered items
   -- should be provided with --exclude.

   -- --------------------------------------------------------------------------
   type Step_Data is record
      Cat              : Extended_Step_Categories  := Unknown;
      Action           : Actions                   := None;
      Negated          : Boolean                   := False;
      -- Set when the step wording carries a negation ("no", "not",
      -- "does not"...). Only meaningful for negatable actions (cf.
      -- BBT.Scenarios.Steps); the check procedures invert their
      -- comparison result when it is set.
      Src_Code         : Unbounded_String          := Null_Unbounded_String;
      Subject_String   : Unbounded_String          := Null_Unbounded_String;
      Object_String    : Unbounded_String          := Null_Unbounded_String;
      Object_File_Name : Unbounded_String          := Null_Unbounded_String;
      File_Type        : Ada.Directories.File_Kind := Ada.Directories.Ordinary_File;

      Commands         : Cmd_List                  := Empty_Cmd_List;
      Code_Span_First  : Natural                   := 0;
      Code_Span_Last   : Natural                   := 0;
      -- Code_Span_First and Code_Span_Last point in Src_Code to the "or"
      -- part that should be replaced when duplicating code.
      -- "- When I run `cmd1` or `cmd2` or `cmd3` whatever comment"
      --                ^ Code_Span_First      ^ Code_Span_Last
      -- That will ultimately be displayed as
      -- "- When I run `cmd1`  whatever comment"
      -- "- When I run `cmd2`  whatever comment"
      -- "- When I run `cmd3`  whatever comment"

      Executable_File  : Boolean                   := False;
      Ignore_Order     : Boolean                   := True;
      Ignore_Patterns  : Ignore_Pattern_Set        := No_Ignore_Pattern;
      Ignore_Regexps   : Ignore_Regexp_List        := No_Ignore_Regexp;
      -- Patterns of the (ignoring ...) clause, masking the volatile
      -- parts on both sides before the comparison: the named patterns
      -- in Ignore_Patterns, the custom regexps in Ignore_Regexps
      -- (cf. docs/cli_features/A300_Ignoring.md)
      File_Content     : Text                      := Empty_Text;
      Syntax_Error     : Boolean                   := False;

      GUI_Role         : Unbounded_String          := Null_Unbounded_String;
      GUI_Access_Name  : Unbounded_String          := Null_Unbounded_String;
      GUI_Widget_State : GUI_Widget_States         := GUI_Any;
      GUI_Widget_Text  : Unbounded_String          := Null_Unbounded_String;
      --  The text expected inside the named widget subtree, for the
      --  GUI_Widget_Contains action
      GUI_Scope_Role   : Unbounded_String          := Null_Unbounded_String;
      GUI_Scope_Name   : Unbounded_String          := Null_Unbounded_String;
      --  The scope clause of a widget step — "the `Volume` slider in
      --  the `Treble` region contains `8`": the container (its role
      --  word and accessible name) the lookup is restricted to, which
      --  is how two regions carrying the same control names are told
      --  apart. Empty when the step addresses the whole application.
      GUI_Contains_Role : Unbounded_String         := Null_Unbounded_String;
      GUI_Contains_Name : Unbounded_String         := Null_Unbounded_String;
      --  The container of the GUI_Widget_Contains_Widget step: the
      --  region (its role word) and its accessible name. The contained
      --  widget stays in GUI_Role and GUI_Access_Name.
      GUI_Entry_Text   : Unbounded_String          := Null_Unbounded_String;
      --  The text to type, for the GUI_Type_Into action; the value to
      --  set, for the GUI_Set_Value action
   end record with Put_Image => Put_Image;

   -- --------------------------------------------------------------------------
   type Step_Type is new Non_Root_Node with record
      Data : Step_Data;
   end record with Put_Image => Put_Image;

   -- --------------------------------------------------------------------------
   procedure Set_Parent  (Step            : in out Step_Type;
                          Parent_Scenario :        Scenarios.Scenario_Access);

   function Create_Step (Info            : Step_Data;
                         Loc             : Location_Type;
                         Parent_Scenario : access Scenarios.Scenario_Type)
                         return Step_Type;

   procedure Put_Image
     (Output : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      S      :        Step_Type);
   procedure Put_Image
     (Output : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      S      :        Step_Data);
   -- Put_Image returns the full image

   function Explain
     (Step : Step_Type) return String;
   -- returns an explanation of the step in natural language

   function Get_Expected (Step : Step_Type'Class) return Text;
   -- returns the expected content of the step: the content provided in
   -- code fenced lines, or the content of the file named by the object,
   -- or the object string itself, or an empty text

   overriding procedure Apply_Filters_To
     (S : in out Step_Type);

  function Parent
    (S : Step_Type) return Scenarios.Scenario_Access
    with Pre => S.Parent /= null;
  -- A Step cannot be created outside of an existing scenario,
  -- this access should never be null.

   -- --------------------------------------------------------------------------
   procedure Set_Filter (S        : in out Step_Type'Class;
                         Filtered :        Boolean);

   -- --------------------------------------------------------------------------
   procedure Set_Has_Syntax_Error (S         : in out Step_Type'Class;
                                   Has_Error :        Boolean);
   function Has_Syntax_Error (S : in out Step_Type'Class) return Boolean;

   -- --------------------------------------------------------------------------
   package Step_Lists is new Ada.Containers.Indefinite_Vectors
     (Positive, Step_Type'Class);
   subtype List is Step_Lists.Vector;
   Empty_Step_List : List renames Step_Lists.Empty_Vector;

   -- --------------------------------------------------------------------------
   function Last_Step
     (S : in out Step_Lists.Vector) return Step_Maybe;

end BBT.Model.Steps;
