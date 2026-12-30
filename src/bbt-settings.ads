-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2024, Lionel Draghi
-- -----------------------------------------------------------------------------

with Bbt_Config;

private package BBT.Settings is
-- Purpose:
--   This package manages global settings, hard coded or from cmd line.

   -- --------------------------------------------------------------------------
   BBT_Version : constant String := Bbt_Config.Crate_Version;

   type Command is (Run,
                    Explain,
                    List_Trace_Topics,
                    List_Keywords,
                    List_Grammar,
                    List_Files,
                    Help,
                    Version,
                    None);

   type Help_Topic is (Base,
                       Filtering,
                       Matching,
                       Ignoring,
                       Other,
                       Debug,
                       Tutorial,
                       Example,
                       Grammar,
                       Keywords,
                       On_All);
   -- Topics are given in importance order, because this order is used when
   -- printing full help with command 'help on_all'

   -- Base_Help : constant String with External_Initialization => "base.md";

   -- --------------------------------------------------------------------------
   Keep_Going            : Boolean    := False; -- if set, do not exit on assertion failure
   Gui                   : Boolean    := False;
   -- --gui: run under the interactive debugger window
   Ignore_Errors         : Boolean    := False; -- if set, return no error code when a test fails
   Warnings_As_Errors    : Boolean    := False;
   No_File_Given         : Boolean    := True;
   Recursive             : Boolean    := False;
   List_Settings         : Boolean    := False;
   Yes                   : Boolean    := False;
   Cleanup               : Boolean    := False;
   Full_Cleanup          : Boolean    := False;
   -- if set (--cleanup=full), the cleanup removes at the end of each
   -- document every file and dir that appeared since a snapshot of the
   -- exec dir taken at document start, whatever created them, instead
   -- of only what bbt itself created
   Strict_Gherkin        : Boolean    := False;
   Generate_JUnit_Report : Boolean    := False;
   No_TTY                : Boolean    := False;
   -- if set, behave as if the standard output was not a terminal:
   -- no status bar, no control sequence; wins over Force_Status_Bar
   Force_Status_Bar      : Boolean    := False;
   Generate_Badge        : Boolean    := False;
   Ignore_Whitespaces    : Boolean    := True;
   Ignore_Casing         : Boolean    := True;
   Ignore_Blank_Lines    : Boolean    := True;
   Scenario_Timeout      : Duration   := 0.0;
   -- Time bound applied to each scenario when set to a non zero value;
   -- no timeout by default
   Current_Command       : Command    := None;
   Current_Topic         : Help_Topic := Base;
   Selection_Mode        : Boolean    := False;
   Gui_Backend_Ran       : Boolean    := False;
   --  Set when the --backend=<kind> launcher has spawned the backend
   --  process and propagated its exit status: BBT.Main then returns
   --  immediately (the run happened in the backend process)
   Debugger_Ran          : Boolean    := False;
   --  Set when the --gui launcher spawned bbt_dbg and propagated its
   --  exit status: this process must return without running the engine.
   subtype Control_Port_Number is Natural range 0 .. 65535;
   function Control_Port return Control_Port_Number;
   procedure Set_Control_Port (Value : String; OK : out Boolean);
   --  Hidden --control=<port> endpoint used by the optional debugger.
   --  Zero, the default, keeps the engine listener-free.

   --  In the default mode no File/Feature/Scenario etc. is filtered except those
   --  provided with --exclude on command line.
   --  But if the user wants to select specific items by using --select, the
   --  Selection_Mode will be set, and all items will be filtered
   --  except those provided with --select or --include.

   -- --------------------------------------------------------------------------
   type Shell_Kind is (Sh, Bash, Dash, Zsh, Fish, Cmd, Powershell, Pwsh);
   -- Shells a shell step may run the command string through
   -- (cf. docs/cli_features/A310_Run_Shell.md)

   function Shell return Shell_Kind;
   -- The shell selected by the --shell option or the BBT_SHELL
   -- environment variable, defaulting to Cmd on Windows and Sh
   -- on the other systems

   procedure Set_Shell (Value : String; OK : out Boolean);
   -- Set the shell from its name, case-insensitive: "sh", "bash",
   -- "dash", "zsh", "fish", "cmd", "powershell" or "pwsh". OK is False
   -- when Value is none of them, and the shell is unchanged.

   function On_Windows return Boolean;
   -- True when bbt runs on Windows

   function Shell_Name (K : Shell_Kind) return String;
   -- The lower case name of the shell, as accepted by Set_Shell

   function Shell_Exe (K : Shell_Kind) return String;
   -- The executable of the shell, resolved through the PATH at run
   -- time: cmd.exe and powershell.exe are preinstalled on every
   -- Windows, pwsh is not

   function Shell_Flag (K : Shell_Kind) return String;
   -- The flag taking the command string as a single argument

   function Shell_Preamble (K : Shell_Kind) return String;
   -- The preamble injected before the command string to fix the shell
   -- semantics: without it, a PowerShell `>` redirection re-encodes
   -- the output as UTF-16

   function Stop_On_Error return Boolean is (not Keep_Going);

   -- --------------------------------------------------------------------------
   function Launch_Directory return String;
   -- Returns Ada.Directories.Current_Directory at bbt launch.

   -- --------------------------------------------------------------------------
   procedure Set_Exec_Dir (Dir_Name : String);
   function Exec_Dir return String;
   -- Dir where the tests will be run, the temp file created, etc.

   procedure Set_Tmp_Dir (Dir_Name : String);
   function Tmp_Dir return String;
   -- Dir where bbt created tmp files are stored.

   procedure Set_JUnit_File (File_Name : String);
   function JUnit_File return String;

   -- --------------------------------------------------------------------------
   function Output_File_Dir return String;
   -- Each spawned command outputs will be output here

   -- --------------------------------------------------------------------------
   procedure Set_Scenario_Timeout (Value : String; OK : out Boolean);
   -- Parse a duration expressed as a number of seconds with an
   -- optional unit, and set Scenario_Timeout accordingly: groups of
   -- digits followed by s, m or h are summed (for instance 1m30s);
   -- a plain number is a number of seconds. OK is False when Value
   -- is not a valid duration, and Scenario_Timeout is unchanged.

   -- --------------------------------------------------------------------------
   -- Operation related to the index file of all run scenarios
   procedure Set_Index_File (File_Name : String);
   function Index_File_Name return String;
   function Index_Dir       return String;

   -- --------------------------------------------------------------------------
   procedure Set_Badge_File_Name (File_Name : String);
   function Badge_File_Name return String;

   --  --------------------------------------------------------------------------
   procedure Set_Gui_Backend (Name : String);
   function Gui_Backend return String;
   --  The GUI backend kind registered with the --backend=<kind> launcher
   --  option, empty when none (cf.
   --  docs/dev/design_discussions.md (D16))

end BBT.Settings;
