-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2024, Lionel Draghi
-- -----------------------------------------------------------------------------

with BBT.IO,
     BBT.Settings,
     BBT.Scenarios,
     BBT.Scenarios.Files,
     BBT.Tests.Filter_List,
     BBT.Writers;

with Ada.Command_Line,
     Ada.Directories,
     Ada.Environment_Variables,
     Ada.Strings.Fixed;

with GNAT.OS_Lib;

use BBT.Scenarios,
    BBT.Scenarios.Files,
    BBT.Settings,
    BBT.Writers;

package body BBT.Cmd_Line is

   -- NB: when changing the options in this package,
   --      do not forget to update the Put_Help child procedure accordingly.

   -- --------------------------------------------------------------------------
   Arg_Counter : Natural := 1;

   -- --------------------------------------------------------------------------
   procedure Go_Next_Arg is
   begin
      Arg_Counter := @ + 1;
   end Go_Next_Arg;

   -- --------------------------------------------------------------------------
   procedure Go_Back_Previous_Arg is
   begin
      Arg_Counter := @ - 1;
   end Go_Back_Previous_Arg;

   -- --------------------------------------------------------------------------
   function On_Last_Arg return Boolean is
      L : constant Boolean := Arg_Counter = Ada.Command_Line.Argument_Count;
   begin
      return L;
   end On_Last_Arg;

   -- --------------------------------------------------------------------------
   function Current_Arg return String is
      S : constant String := Ada.Command_Line.Argument (Arg_Counter);
   begin
      return S;
   end Current_Arg;

   -- --------------------------------------------------------------------------
   function More_Args return Boolean is
      B : constant Boolean := Arg_Counter <= Ada.Command_Line.Argument_Count;
   begin
      return B;
   end More_Args;

   -- --------------------------------------------------------------------------
   function Dash_To_Underscore (S : String) return String is
      Tmp           : String (S'Range);
      Conversion_On : Boolean := False;
      -- The conversion starts after the first letter, otherwise we
      -- end up converting --list to __list.
   begin
      for I in S'Range loop
         if S (I) = '-' and Conversion_On then
            Tmp (I) := '_';
         else
            Tmp (I) := S (I);
         end if;

         if S (I) /= '-' then
            Conversion_On := True;
         end if;
      end loop;
      return Tmp;
   end Dash_To_Underscore;

   -- --------------------------------------------------------------------------
   function Shell_List_Image (From : Settings.Shell_Kind :=
                                 Settings.Shell_Kind'First)
                               return String is
   -- The list of the valid --shell values, e.g. "sh, bash, ..."
     (Settings.Shell_Name (From)
      & (if From = Settings.Shell_Kind'Last then ""
         else ", " & Shell_List_Image (Settings.Shell_Kind'Succ (From))));

   -- --------------------------------------------------------------------------
   procedure Set_Shell_Option (Value : String) is
   -- Common processing of the --shell option value and of the BBT_SHELL
   -- environment variable
      OK : Boolean;
   begin
      Settings.Set_Shell (Value, OK);
      if not OK then
         IO.Put_Error ("invalid shell """ & Value
                       & """, expecting one of " & Shell_List_Image);
      end if;
   end Set_Shell_Option;

   -- --------------------------------------------------------------------------
   procedure Replace_By_Debugger is
   --  Delegate an interactive run to the optional bbt_dbg executable.
   --  The original arguments are preserved; --engine tells the debugger
   --  which executable variant it must launch back as the engine.
      use GNAT.OS_Lib;

      Exe_Name  : constant String := "bbt_dbg";
      Full_Path : constant GNAT.OS_Lib.String_Access :=
        GNAT.OS_Lib.Locate_Exec_On_Path (Exe_Name);
      Command   : constant String := Ada.Command_Line.Command_Name;
      Resolved  : constant GNAT.OS_Lib.String_Access :=
        (if Ada.Strings.Fixed.Index (Command, "/") = 0
           and then Ada.Strings.Fixed.Index (Command, "\") = 0
         then GNAT.OS_Lib.Locate_Exec_On_Path (Command)
         else null);
      Engine    : constant String :=
        (if Resolved /= null then Resolved.all else Command);

      Args : GNAT.OS_Lib.Argument_List
        (1 .. Ada.Command_Line.Argument_Count + 1);
      Last : Natural := 0;
      Code : Integer;
   begin
      if Full_Path = null then
         IO.Put_Error
           (Exe_Name
            & " executable not found in PATH; install it with: alr install "
            & Exe_Name);
      else
         for I in 1 .. Ada.Command_Line.Argument_Count loop
            Last := Last + 1;
            Args (Last) := new String'(Ada.Command_Line.Argument (I));
         end loop;
         Last := Last + 1;
         Args (Last) := new String'("--engine=" & Engine);

         Code := GNAT.OS_Lib.Spawn
           (Program_Name => Full_Path.all,
            Args         => Args (1 .. Last));
         if Code < 0 then
            IO.Put_Error ("cannot spawn " & Exe_Name);
         else
            Settings.Debugger_Ran := True;
            Ada.Command_Line.Set_Exit_Status
              (Ada.Command_Line.Exit_Status (Code mod 256));
         end if;
      end if;
   end Replace_By_Debugger;

   -- --------------------------------------------------------------------------
   procedure Replace_By_Backend is
   --  The bbt process replaces itself with the bbt_<kind> backend
   --  executable found in the PATH, forwarding the command line
   --  arguments unchanged, except for the --backend=<kind> option
   --  itself.
   --  If the executable is not found, bbt fails before running any
   --  scenario (cf. docs/dev/design_discussions.md (D16)).
      use GNAT.OS_Lib;

      Exe_Name  : constant String := "bbt_" & Settings.Gui_Backend;
      Full_Path : constant GNAT.OS_Lib.String_Access :=
        GNAT.OS_Lib.Locate_Exec_On_Path (Exe_Name);

      Ignore  : constant String := "--backend=";
      --  The launcher option forwarded as skipped argument, see below

      Args : GNAT.OS_Lib.Argument_List (1 .. Ada.Command_Line.Argument_Count);
      Last : Natural := 0;
      Code : Integer;

   begin
      if Full_Path = null then
         IO.Put_Error
           (Exe_Name
            & " executable not found in PATH; install it with: alr install "
            & Exe_Name);
      else
         --  Forward the arguments unchanged, minus the
         --  --backend=<kind> option itself
         for I in 1 .. Ada.Command_Line.Argument_Count loop
            if Ada.Strings.Fixed.Index (Ada.Command_Line.Argument (I), Ignore)
               /= 1
            then
               Last := Last + 1;
               Args (Last) := new String'(Ada.Command_Line.Argument (I));
            end if;
         end loop;

         Code := GNAT.OS_Lib.Spawn (Program_Name => Full_Path.all,
                                    Args         => Args (1 .. Last));

         --  The flag means "the process was replaced by the backend
         --  executable, whose exit status is already propagated": it
         --  must only be set when the spawn succeeded, otherwise the
         --  driver would exit silently on a failed handover (the
         --  Some_Error path below reports it instead).
         if Code < 0 then
            IO.Put_Error ("cannot spawn " & Exe_Name);
         else
            Settings.Gui_Backend_Ran := True;
            Ada.Command_Line.Set_Exit_Status
              (Ada.Command_Line.Exit_Status (Code mod 256));
         end if;
      end if;
   end Replace_By_Backend;

   -- --------------------------------------------------------------------------
   procedure Set_Cleanup_Option (Value : String) is
   -- Common processing of the --cleanup= option value
   begin
      if Value = "full" then
         Settings.Cleanup      := True;
         Settings.Full_Cleanup := True;
      else
         IO.Put_Error ("invalid cleanup value """ & Value
                       & """, expecting full");
      end if;
   end Set_Cleanup_Option;

   -- --------------------------------------------------------------------------
   procedure Set_Cmd (C : Settings.Command) is
   begin
      if Current_Command = None then
         Current_Command := C;
      else
         IO.Put_Error ("Cannot have both " & Current_Command'Image
                       & " and " & C'Image & " on command line");
      end if;
   end Set_Cmd;

   -- --------------------------------------------------------------------------
   procedure Put_Settings                           is separate;
   procedure Put_Help (Topic : Settings.Help_Topic) is separate;
   procedure Put_Trace_Topics                       is separate;

   -- --------------------------------------------------------------------------
   procedure Analyze is

      use BBT.IO,
          Ada.Directories;

   begin
      -- -----------------------------------------------------------------------
      -- NB: command line, including arguments should comply with GNU Coding
      -- standards
      -- (https://www.gnu.org/software/libc/manual/html_node/Argument-Syntax.html)

      if Ada.Command_Line.Argument_Count = 0 then
         Set_Cmd (Settings.Help);
         -- If bbt is called without parameter, Help is the default command.
         -- But if the command line is populated, and no command given,
         -- then the default command is Run.
         return;
      end if;

      -- The BBT_SHELL environment variable overrides the default shell;
      -- the --shell option will in turn override it
      if Ada.Environment_Variables.Exists ("BBT_SHELL") then
         Set_Shell_Option (Ada.Environment_Variables.Value ("BBT_SHELL"));
      end if;

      Opt_Analysis_Loop : while More_Args loop

         declare
            -- arg are either a command or option, in which case we
            -- neutralize the '-' character to have
            -- --list_item = --list-item
            -- or a file name, in which case it remain.
            File : constant String := Current_Arg;
            Cmd  : constant String := Dash_To_Underscore (Current_Arg);
            use Tests.Filter_List;

         begin

            -- First check obsolete options
            if Cmd = "-o" or Cmd = "--output" then
               Put_Warning ("-o and --output options deprecated, use --index instead");

            elsif Cmd in "create_template" | "ct" then
               Put_Warning ("ct and create_template commands deprecated, use `help example` or `help tutorial` instead");

            elsif Cmd in "list_grammar" | "lg" then
               Put_Warning ("lg and list_grammar commands deprecated since v0.3.0, use `help grammar` instead");

            elsif Cmd in "list_keywords" | "lk" then
               Put_Warning ("lk and list_keywords commands deprecated since v0.3.0, use `help keywords` instead");

            end if;

            -- Commands --------------------------------------------------------
            if Cmd = "run" then
               Set_Cmd (Run);

            elsif Cmd = "tt" then
               Set_Cmd (List_Trace_Topics);

            elsif Cmd in "help" | "he" | "-h" | "--help" then
               Set_Cmd (Help);
               if not On_Last_Arg then
                  -- help may be followed by an help topic
                  Go_Next_Arg;
                  if Help_Topic'Valid_Value (Current_Arg) then
                     Settings.Current_Topic := Help_Topic'Value (Current_Arg);
                  else
                     -- Oups, next arg is not an help topic, let' go back
                     Go_Back_Previous_Arg;
                  end if;
               end if;

            elsif Cmd in "explain" | "ex" then
               Set_Cmd (Explain);

            elsif Cmd in "list_files" | "lf" then
               Set_Cmd (List_Files);

               -- Options ------------------------------------------------------
            elsif Cmd = "-o" or Cmd = "--output" or Cmd = "--index"
            then
               if On_Last_Arg then
                  IO.Put_Error (Cmd & " must be followed by a file name");
               else
                  Go_Next_Arg;
                  Settings.Set_Index_File (Current_Arg);
               end if;

               declare
                  Writer_Found : Boolean := False;
                  Format       : Writers.Output_Format;
                  File_Name    : constant String := Settings.Index_File_Name;
               begin
                  Writers.File_Format (File_Name    => File_Name,
                                       Found        => Writer_Found,
                                       Found_Format => Format);
                  if Writer_Found then
                     Writers.Enable_Output (For_Format => Format,
                                            File_Name  => File_Name);

                  else
                     IO.Put_Error
                       ("Unknown format for file """ & File_Name & """");

                  end if;
               end;

               --  elsif Arg = "-ot" or Arg = "--output_tag" then
               --     Next_Arg;
               --     -- Fixme: opt -ot / --output_tag not yet coded

            elsif Cmd = "--junit" then
               if On_Last_Arg then
                  IO.Put_Error (Cmd & " must be followed by a file name");
               else
                  Go_Next_Arg;
                  Settings.Generate_JUnit_Report := True;
                  Settings.Set_JUnit_File (Current_Arg);
               end if;

            elsif Cmd = "--scenario_timeout" then
               if On_Last_Arg then
                  IO.Put_Error (Cmd & " must be followed by a duration");
               else
                  Go_Next_Arg;
                  declare
                     OK : Boolean;
                  begin
                     Settings.Set_Scenario_Timeout (Current_Arg, OK);
                     if not OK then
                        IO.Put_Error ("invalid duration """
                                      & Current_Arg & """");
                     end if;
                  end;
               end if;

            elsif Cmd = "-ed" or Cmd = "--exec_dir" then
               if On_Last_Arg then
                  IO.Put_Error (Cmd & " must be followed by a file name");
               else
                  Go_Next_Arg;
                  Settings.Set_Exec_Dir (Current_Arg);
               end if;

            elsif Cmd = "-td" or Cmd = "--tmp_dir" then
               if On_Last_Arg then
                  IO.Put_Error (Cmd & " must be followed by a file name");
               else
                  Go_Next_Arg;
                  Settings.Set_Tmp_Dir (Current_Arg);
               end if;

            elsif Ada.Strings.Fixed.Index (Cmd, "--shell=") = 1 then
               Set_Shell_Option
                 (Cmd (Ada.Strings.Fixed.Index (Cmd, "=") + 1 .. Cmd'Last));

            elsif Cmd = "--shell" then
               if On_Last_Arg then
                  IO.Put_Error (Cmd & " must be followed by a shell name");
               else
                  Go_Next_Arg;
                  Set_Shell_Option (Current_Arg);
               end if;

            elsif Ada.Strings.Fixed.Index (Cmd, "--backend=") = 1 then
               --  GUI backend launcher (cf.
               --  docs/dev/design_discussions.md (D16)): the exact
               --  "--gui" form below runs the interactive debugger,
               --  --backend=<kind> delegates the run to the backend
               --  executable
               Settings.Set_Gui_Backend
                 (Cmd (Ada.Strings.Fixed.Index (Cmd, "=") + 1 .. Cmd'Last));

            elsif Cmd = "-r" or Cmd = "--recursive" then
               Settings.Recursive := True;

            elsif Cmd = "-k" or Cmd = "--keep_going" then
               Settings.Keep_Going := True;

            elsif Ada.Strings.Fixed.Index (Cmd, "--control=") = 1 then
               --  Hidden endpoint option added by bbt_dbg. It is not a
               --  user option and therefore does not appear in Put_Help.
               declare
                  Value : constant String :=
                    Cmd (Ada.Strings.Fixed.Index (Cmd, "=") + 1 .. Cmd'Last);
                  OK    : Boolean;
               begin
                  Settings.Set_Control_Port (Value, OK);
                  if not OK then
                     IO.Put_Error
                       ("invalid control port """ & Value &
                        """, expecting an integer in 1 .. 65535");
                  end if;
               end;

            elsif Cmd = "--gui" then
               Settings.Gui := True;

            elsif Cmd = "-Werror" then
               Settings.Warnings_As_Errors := True;

            elsif Ada.Strings.Fixed.Index (Cmd, "--cleanup=") = 1 then
               Set_Cleanup_Option
                 (Cmd (Ada.Strings.Fixed.Index (Cmd, "=") + 1 .. Cmd'Last));

            elsif Cmd = "-c" or Cmd = "--cleanup" then
               Settings.Cleanup := True;

            elsif Cmd = "--yes" then
               Settings.Yes := True;

            elsif Cmd = "-v" or Cmd = "--verbose" then
               IO.Set_Verbosity_Threshold (Verbose);

            elsif Cmd = "-V" or Cmd = "--version" then
               Set_Cmd (Version);

            elsif Cmd = "-q" or Cmd = "--quiet" then
               IO.Set_Verbosity_Threshold (Quiet);

            elsif Cmd = "--strict" then
               Settings.Strict_Gherkin := True;

            elsif Cmd = "-sb" or Cmd = "--status_bar" then
               --  Obsolete option: the status bar is now the default.
               --  It is kept only to warn the user, and is no more
               --  documented in the help.
               Put_Warning ("-sb and --status_bar options deprecated, "
                            & "the status bar is now enabled by default, "
                            & "use --no_tty to disable it");

            elsif Cmd = "-nt" or Cmd = "--no_tty" then
               Settings.No_TTY := True;

            elsif Cmd = "--force_status_bar" then
               --  Debugging option, not a user option, and on purpose
               --  not documented in the help: used by the feature tests
               --  themselves, that run the nested bbt through pipes, to
               --  force the bar despite the terminal detection
               Settings.Force_Status_Bar := True;

            elsif Cmd = "-gb" or Cmd = "--generate_badge" then
               if On_Last_Arg then
                  IO.Put_Error (Cmd & " must be followed by a file name");
               else
                  Go_Next_Arg;
                  Settings.Generate_Badge := True;
                  Settings.Set_Badge_File_Name (Current_Arg);
               end if;

               -- Matching options ---------------------------------------------
            elsif Cmd = "-iw" or Cmd = "--ignore_whitespaces" then
               Settings.Ignore_Whitespaces := True;

            elsif Cmd = "-ic" or Cmd = "--ignore_casing" then
               Settings.Ignore_Casing := True;

            elsif Cmd = "-ibl" or Cmd = "--ignore_blank_lines" then
               Settings.Ignore_Blank_Lines := True;

            elsif Cmd = "-hm" or Cmd = "--human_match" then
               Settings.Ignore_Whitespaces := True;
               Settings.Ignore_Casing      := True;
               Settings.Ignore_Blank_Lines := True;

            elsif Cmd = "-em" or Cmd = "--exact_match" then
               Settings.Ignore_Whitespaces := False;
               Settings.Ignore_Casing      := False;
               Settings.Ignore_Blank_Lines := False;

               -- Debug options ------------------------------------------------
            elsif Cmd = "-d" then
               if On_Last_Arg then
                  IO.Put_Error ("-d may be followed by ");
                  for T in IO.Topics loop
                     IO.Put_Line (T'Image);
                  end loop;
               else
                  Go_Next_Arg;
                  if Topics'Valid_Value (Current_Arg)
                  then
                     -- -d is followed by the topic to watch
                     Enable_Topic (Topic => Topics'Value (Current_Arg));
                  else
                     -- there is only -d
                     Set_Verbosity_Threshold (Debug);
                     Go_Back_Previous_Arg;
                  end if;
               end if;

            elsif Cmd = "-ls" then
               Settings.List_Settings := True;

               -- Filtering options --------------------------------------------
            elsif Cmd in "-e" | "--exclude" then
               if On_Last_Arg then
                  IO.Put_Error (Cmd & " must be followed by a string");
               else
                  Go_Next_Arg;
                  Add_Filter (Pattern => Current_Arg,
                              Target  => Apply_To_All,
                              Mode    => Exclude);
               end if;

            elsif Cmd in "-i" | "--include" then
               if On_Last_Arg then
                  IO.Put_Error (Cmd & " must be followed by a string");
               else
                  Go_Next_Arg;
                  Add_Filter (Pattern => Current_Arg,
                              Target  => Apply_To_All,
                              Mode    => Include);
               end if;

            elsif Cmd in "-s" | "--select" then
               if On_Last_Arg then
                  IO.Put_Error (Cmd & " must be followed by a string");
               else
                  Go_Next_Arg;
                  Settings.Selection_Mode := True;
                  -- Set_Global_Mode (M => Selection);
                  Add_Filter (Pattern => Current_Arg,
                              Target  => Apply_To_All,
                              Mode    => Include);
               end if;

               -- File processing ----------------------------------------------
            elsif Ada.Directories.Exists (File) then
               -- if it's not an option, its a file name
               case Kind (File) is
               when Directory =>
                  Settings.No_File_Given := False;
                  Scenarios.Files.Find_Documents
                    (Dir       => File,
                     Recursive => Settings.Recursive);

               when Ordinary_File =>
                  Settings.No_File_Given := False;
                  Scenarios.Files.Add_Document (File);

               when Special_File =>
                  IO.Put_Error ("Unknown file type """ & File & """");
                  return;

               end case;

            else
               IO.Put_Error ("Unknown option or file """ & File & """");

            end if;

            if IO.Some_Error then return; end if;
            -- No need to further analyze command line, or to do
            -- Options_Coherency_Tests.
         end;

         Go_Next_Arg;

      end loop Opt_Analysis_Loop;

      -- --------------------------------------------------------------------------
      --  Interactive debugger launcher: it comes before backend delegation,
      --  so bbt_dbg can forward --backend to the engine variant it starts.
      if Settings.Gui
        and then Settings.Control_Port = 0
        and then Current_Command in Run | None
      then
         Replace_By_Debugger;
         return;
      end if;

      -- --------------------------------------------------------------------------
      --  GUI backend launcher: when --backend=<kind> was given, the bbt
      --  process is replaced by the backend executable, and nothing
      --  runs in this bbt process
      if Settings.Gui_Backend /= "" then
         Replace_By_Backend;
         return;
      end if;

      if Debug_Mode then
         Put_Settings;
      end if;

   end Analyze;

end BBT.Cmd_Line;
