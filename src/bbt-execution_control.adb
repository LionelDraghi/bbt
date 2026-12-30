-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- -----------------------------------------------------------------------------

-- -----------------------------------------------------------------------------

with Ada.Containers.Indefinite_Ordered_Maps;

package body BBT.Execution_Control is

   use type Text_Utilities.Text;

   The_Controller : access Controller'Class := null;
   Source_Listener : Access_To_Source_Listener := null;

   --  The verbatim source texts of the analyzed files, keyed on the
   --  normalized file names that locations carry (case sensitive: both
   --  the store key and the lookup keys come from the same location
   --  normalization).
   package Source_Maps is
     new Ada.Containers.Indefinite_Ordered_Maps
       (Key_Type     => String,
        Element_Type => Text_Utilities.Text);

   protected Source_Store is
      procedure Set (File_Name : String; Content : Text_Utilities.Text);
      function  Get (File_Name : String) return Text_Utilities.Text;
   private
      Sources : Source_Maps.Map;
   end Source_Store;

   protected body Source_Store is

      procedure Set (File_Name : String; Content : Text_Utilities.Text) is
      begin
         Sources.Include (Key      => File_Name,
                          New_Item => Content);
      end Set;

      function Get (File_Name : String) return Text_Utilities.Text is
      begin
         if Sources.Contains (File_Name) then
            return Sources.Element (File_Name);
         else
            return Text_Utilities.Empty_Text;
         end if;
      end Get;

   end Source_Store;

   -- --------------------------------------------------------------------------
   procedure Set_Source_Listener (To : Access_To_Source_Listener) is
   begin
      Source_Listener := To;
   end Set_Source_Listener;

   -- --------------------------------------------------------------------------
   procedure Set_Source (File_Name : String;
                         Content   : Text_Utilities.Text) is
   begin
      Source_Store.Set (File_Name, Content);
      if Source_Listener /= null then
         Source_Listener.all (File_Name, Content);
      end if;
   end Set_Source;

   -- --------------------------------------------------------------------------
   function Get_Source (File_Name : String) return Text_Utilities.Text is
     (Source_Store.Get (File_Name));

   --  The runtime has one execution thread; controller readers only
   --  release it. Wait_Generation therefore identifies the single halt
   --  currently prepared by that thread.
   type Generation_Type is mod 2**64;

   protected Control_State is
      procedure Registered;
      procedure Cleared;
      procedure Do_Continue (To : Scope);
      procedure Do_Finish;
      procedure Set_Pause_On_Err (On : Boolean);
      procedure Prepare_Halt
        (Where       : Scope;
         Should_Stop : out Boolean);
      procedure Prepare_Error_Halt
        (Should_Stop : out Boolean);
      entry Wait_Release;
      function  Mode_Interactive  return Boolean;
      function  Pending_For (Where : Scope) return Boolean;
      function  Halt_Errors       return Boolean;
      function  Paused_On_Error   return Boolean;
   private
      Interactive         : Boolean := False;
      Run_To              : Scope   := Next_Step;
      Finished            : Boolean := False;
      Paused_On_Err       : Boolean := True;
      Release_Generation  : Generation_Type := 0;
      Wait_Generation     : Generation_Type := 0;
   end Control_State;

   protected body Control_State is

      procedure Registered is
      begin
         Interactive        := True;
         Run_To             := Next_Step;
         Finished           := False;
         Paused_On_Err      := True;
         Release_Generation := Release_Generation + 1;
      end Registered;

      procedure Cleared is
      begin
         Interactive        := False;
         Run_To             := Next_Step;
         Finished           := False;
         Paused_On_Err      := True;
         Release_Generation := Release_Generation + 1;
      end Cleared;

      procedure Do_Continue (To : Scope) is
      begin
         Run_To             := To;
         Release_Generation := Release_Generation + 1;
      end Do_Continue;

      procedure Do_Finish is
      begin
         Finished           := True;
         Release_Generation := Release_Generation + 1;
      end Do_Finish;

      procedure Set_Pause_On_Err (On : Boolean) is
      begin
         Paused_On_Err := On;
      end Set_Pause_On_Err;

      procedure Prepare_Halt
        (Where       : Scope;
         Should_Stop : out Boolean)
      is
      begin
         Wait_Generation := Release_Generation;
         Should_Stop := Interactive
           and then not Finished
           and then Where = Run_To;
      end Prepare_Halt;

      procedure Prepare_Error_Halt
        (Should_Stop : out Boolean)
      is
      begin
         Wait_Generation := Release_Generation;
         Should_Stop := Interactive
           and then not Finished
           and then Paused_On_Err;
      end Prepare_Error_Halt;

      entry Wait_Release when
        Release_Generation /= Wait_Generation
        or else not Interactive
        or else Finished
      is
      begin
         null;
      end Wait_Release;

      function Mode_Interactive return Boolean is (Interactive);

      function Pending_For (Where : Scope) return Boolean is
        ((not Finished) and then (Where = Run_To));

      function Halt_Errors return Boolean is
        ((not Finished) and then Paused_On_Err);

      function Paused_On_Error return Boolean is (Paused_On_Err);

   end Control_State;

   -- --------------------------------------------------------------------------
   procedure Set_Controller (C : not null access Controller'Class) is
   begin
      The_Controller := C.all'Access;
      Control_State.Registered;
      --  Run_To is initialized to Next_Step: the first stop targets
      --  the next executable step.
   end Set_Controller;

   -- --------------------------------------------------------------------------
   procedure Clear_Controller is
   begin
      The_Controller := null;
      Control_State.Cleared;
   end Clear_Controller;

   -- --------------------------------------------------------------------------
   procedure Notify (E : Event) is
   begin
      if The_Controller /= null then
         The_Controller.all.Handle (E);
      end if;
   end Notify;

   -- --------------------------------------------------------------------------
   procedure Wait_If_Needed (Should_Stop : Boolean) is
   begin
      if Should_Stop then
         Control_State.Wait_Release;
      end if;
   end Wait_If_Needed;

   -- --------------------------------------------------------------------------
   procedure Notify_And_Halt (E : Event; Where : Scope) is
      Should_Stop : Boolean;
   begin
      Control_State.Prepare_Halt (Where, Should_Stop);
      if Should_Stop or else E.Kind = After_Step then
         Notify (E);
      end if;
      Wait_If_Needed (Should_Stop);
   end Notify_And_Halt;

   -- --------------------------------------------------------------------------
   procedure Notify_And_Halt_On_Error (E : Event) is
      Should_Stop : Boolean;
   begin
      Control_State.Prepare_Error_Halt (Should_Stop);
      Should_Stop := Should_Stop and then E.Failed;
      Notify (E);
      Wait_If_Needed (Should_Stop);
   end Notify_And_Halt_On_Error;

   -- --------------------------------------------------------------------------
   procedure Continue (To : Scope := Next_Step) is
   begin
      Control_State.Do_Continue (To);
   end Continue;

   -- --------------------------------------------------------------------------
   procedure Finish is
   begin
      Control_State.Do_Finish;
   end Finish;

   -- --------------------------------------------------------------------------
   procedure Set_Pause_On_Error (On : Boolean) is
   begin
      Control_State.Set_Pause_On_Err (On);
   end Set_Pause_On_Error;

   -- --------------------------------------------------------------------------
   function Pause_On_Error return Boolean is (Control_State.Paused_On_Error);

   -- --------------------------------------------------------------------------
   function Stopping_At (Where : Scope) return Boolean is
     (Control_State.Mode_Interactive
      and then Control_State.Pending_For (Where));

   -- --------------------------------------------------------------------------
   function Stopping_On_Error return Boolean is
     (Control_State.Halt_Errors);

   -- --------------------------------------------------------------------------
   function Controls_Execution return Boolean is (Control_State.Mode_Interactive);

   -- --------------------------------------------------------------------------
   procedure Halt (Where : Scope) is
      Should_Stop : Boolean;
   begin
      Control_State.Prepare_Halt (Where, Should_Stop);
      Wait_If_Needed (Should_Stop);
   end Halt;

   -- --------------------------------------------------------------------------
   procedure Halt_On_Error is
      Should_Stop : Boolean;
   begin
      Control_State.Prepare_Error_Halt (Should_Stop);
      Wait_If_Needed (Should_Stop);
   end Halt_On_Error;

end BBT.Execution_Control;
