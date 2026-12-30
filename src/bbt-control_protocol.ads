--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.Containers.Vectors;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Interfaces;

package BBT.Control_Protocol is
   use Interfaces;
   use type Ada.Strings.Unbounded.Unbounded_String;

   subtype U16 is Interfaces.Unsigned_16;
   subtype U64 is Interfaces.Unsigned_64;

   Protocol_Version : constant U16 := 1;
   Max_Payload_Length : constant U64 := 64 * 1024 * 1024;
   Max_Collection_Count : constant U64 := 1_000_000;
   Token_Length : constant Positive := 64;

   Protocol_Error : exception;
   Connection_Closed : exception;

   type Message_Kind is
     (Handshake_Msg, Handshake_Ack_Msg, Source_Msg, Event_Msg, Output_Msg,
      Continue_Msg, Finish_Msg, Pause_On_Error_Msg, Close_Msg, Error_Msg,
      Model_Msg);

   type Event_Kind is
     (Execution_Started, Before_File, Before_Feature, Before_Scenario,
      Before_Step, After_Step, Execution_Finished);

   type Scope is (Next_Step, Next_Scenario, Next_Feature, Next_File);

   type Location_Data is record
      File   : Ada.Strings.Unbounded.Unbounded_String :=
        Ada.Strings.Unbounded.Null_Unbounded_String;
      Line   : U64 := 0;
      Column : U64 := 0;
   end record;

   type Event_Data is record
      Kind         : Event_Kind := Execution_Started;
      Location     : Location_Data :=
        (File   => Ada.Strings.Unbounded.Null_Unbounded_String,
         Line   => 0,
         Column => 0);
      Failed       : Boolean := False;
      Label        : Ada.Strings.Unbounded.Unbounded_String :=
        Ada.Strings.Unbounded.Null_Unbounded_String;
      Feature      : Ada.Strings.Unbounded.Unbounded_String :=
        Ada.Strings.Unbounded.Null_Unbounded_String;
      Is_Background : Boolean := False;
   end record;

   package String_Lists is new Ada.Containers.Vectors
     (Index_Type => Positive,
      Element_Type => Ada.Strings.Unbounded.Unbounded_String);
   subtype String_List is String_Lists.Vector;

   type Source_Data is record
      File_Name : Ada.Strings.Unbounded.Unbounded_String :=
        Ada.Strings.Unbounded.Null_Unbounded_String;
      Lines     : String_List := String_Lists.Empty_Vector;
   end record;

   type Scenario_Info is record
      Name : Ada.Strings.Unbounded.Unbounded_String :=
        Ada.Strings.Unbounded.Null_Unbounded_String;
      Line : U64 := 0;
   end record;

   package Scenario_Lists is new Ada.Containers.Vectors
     (Index_Type => Positive, Element_Type => Scenario_Info);
   subtype Scenario_List is Scenario_Lists.Vector;

   type Feature_Info is record
      Name      : Ada.Strings.Unbounded.Unbounded_String :=
        Ada.Strings.Unbounded.Null_Unbounded_String;
      Line      : U64 := 0;
      Scenarios : Scenario_List := Scenario_Lists.Empty_Vector;
   end record;

   package Feature_Lists is new Ada.Containers.Vectors
     (Index_Type => Positive, Element_Type => Feature_Info);
   subtype Feature_List is Feature_Lists.Vector;

   type Document_Info is record
      Name             : Ada.Strings.Unbounded.Unbounded_String :=
        Ada.Strings.Unbounded.Null_Unbounded_String;
      Line             : U64 := 0;
      Direct_Scenarios : Scenario_List := Scenario_Lists.Empty_Vector;
      Features         : Feature_List := Feature_Lists.Empty_Vector;
   end record;

   package Document_Lists is new Ada.Containers.Vectors
     (Index_Type => Positive, Element_Type => Document_Info);
   subtype Document_List is Document_Lists.Vector;

   type Model_Data is record
      Total_Steps : U64 := 0;
      Documents   : Document_List := Document_Lists.Empty_Vector;
   end record;

   function Valid_Token (Token : String) return Boolean;
   function To_Hex (Bytes : Ada.Streams.Stream_Element_Array) return String;

end BBT.Control_Protocol;
