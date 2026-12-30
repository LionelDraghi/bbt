--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.Characters.Latin_1;
with Ada.Strings;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with BBT.Control_Protocol.Messages;

package body BBT_Dbg.JSON is

   use Ada.Strings.Unbounded;
   use BBT.Control_Protocol;

   procedure Append_JSON_String
     (Result   : in out Unbounded_String;
      Value : String)
   is
      Hex : constant String := "0123456789abcdef";

      procedure Append_Escape (B : Natural) is
      begin
         Append (Result, Ada.Characters.Latin_1.Reverse_Solidus);
         Append (Result, "u00");
         Append (Result, Hex (B / 16 + 1));
         Append (Result, Hex (B mod 16 + 1));
      end Append_Escape;
   begin
      Append (Result, '"');
      for C of Value loop
         declare
            B : constant Natural := Character'Pos (C);
         begin
            case B is
               when 34 =>
                  Append (Result, Ada.Characters.Latin_1.Reverse_Solidus);
                  Append (Result, '"');
               when 92 =>
                  Append (Result, Ada.Characters.Latin_1.Reverse_Solidus);
                  Append (Result, Ada.Characters.Latin_1.Reverse_Solidus);
               when 0 .. 31 | 127 .. 255 =>
                  Append_Escape (B);
               when others =>
                  Append (Result, C);
            end case;
         end;
      end loop;
      Append (Result, '"');
   end Append_JSON_String;

   function Number (Value : U64) return String is
     (Ada.Strings.Fixed.Trim (U64'Image (Value), Ada.Strings.Both));

   function Boolean_Image (Value : Boolean) return String is
     (if Value then "true" else "false");

   function Event_Name (Kind : Event_Kind) return String is
   begin
      case Kind is
         when Execution_Started   => return "execution_started";
         when Before_File         => return "before_file";
         when Before_Feature      => return "before_feature";
         when Before_Scenario     => return "before_scenario";
         when Before_Step         => return "before_step";
         when After_Step          => return "after_step";
         when Execution_Finished  => return "execution_finished";
      end case;
   end Event_Name;

   procedure Append_Scenarios
     (Result  : in out Unbounded_String;
      List : Scenario_List)
   is
   begin
      Append (Result, "[");
      for I in List.First_Index .. List.Last_Index loop
         if I > List.First_Index then
            Append (Result, ",");
         end if;
         Append (Result, "{""name"":");
         Append_JSON_String (Result, To_String (List (I).Name));
         Append (Result, ",""line"":" & Number (List (I).Line) & "}");
      end loop;
      Append (Result, "]");
   end Append_Scenarios;

   procedure Append_Features
     (Result  : in out Unbounded_String;
      List : Feature_List)
   is
   begin
      Append (Result, "[");
      for I in List.First_Index .. List.Last_Index loop
         if I > List.First_Index then
            Append (Result, ",");
         end if;
         Append (Result, "{""name"":");
         Append_JSON_String (Result, To_String (List (I).Name));
         Append (Result, ",""line"":" & Number (List (I).Line));
         Append (Result, ",""scenarios"":");
         Append_Scenarios (Result, List (I).Scenarios);
         Append (Result, "}");
      end loop;
      Append (Result, "]");
   end Append_Features;

   procedure Append_Documents
     (Result  : in out Unbounded_String;
      List : Document_List)
   is
   begin
      Append (Result, "[");
      for I in List.First_Index .. List.Last_Index loop
         if I > List.First_Index then
            Append (Result, ",");
         end if;
         Append (Result, "{""name"":");
         Append_JSON_String (Result, To_String (List (I).Name));
         Append (Result, ",""line"":" & Number (List (I).Line));
         Append (Result, ",""scenarios"":");
         Append_Scenarios (Result, List (I).Direct_Scenarios);
         Append (Result, ",""features"":");
         Append_Features (Result, List (I).Features);
         Append (Result, "}");
      end loop;
      Append (Result, "]");
   end Append_Documents;

   function Image (Item : BBT.Control_Protocol.Frames.Frame) return String is
      Result : Unbounded_String;
   begin
      case Item.Header.Kind is
         when Source_Msg =>
            declare
               Source : Source_Data;
            begin
               BBT.Control_Protocol.Messages.Decode_Source (Item, Source);
               Append (Result, "{""kind"":""source"",""file"":");
               Append_JSON_String (Result, To_String (Source.File_Name));
               Append (Result, ",""lines"":");
               Append (Result, "[");
               for I in Source.Lines.First_Index .. Source.Lines.Last_Index loop
                  if I > Source.Lines.First_Index then
                     Append (Result, ",");
                  end if;
                  Append_JSON_String (Result, To_String (Source.Lines (I)));
               end loop;
               Append (Result, "]}");
            end;

         when Model_Msg =>
            declare
               Model : Model_Data;
            begin
               BBT.Control_Protocol.Messages.Decode_Model (Item, Model);
               Append (Result, "{""kind"":""model"",""total_steps"":");
               Append (Result, Number (Model.Total_Steps));
               Append (Result, ",""documents"":");
               Append_Documents (Result, Model.Documents);
               Append (Result, "}");
            end;

         when Event_Msg =>
            declare
               Event : Event_Data;
            begin
               BBT.Control_Protocol.Messages.Decode_Event (Item, Event);
               Append (Result, "{""kind"":""event"",""event"":");
               Append_JSON_String (Result, Event_Name (Event.Kind));
               Append (Result, ",""file"":");
               Append_JSON_String (Result, To_String (Event.Location.File));
               Append (Result, ",""line"":" & Number (Event.Location.Line));
               Append (Result, ",""column"":" & Number (Event.Location.Column));
               Append (Result, ",""failed"":" & Boolean_Image (Event.Failed));
               Append (Result, ",""label"":");
               Append_JSON_String (Result, To_String (Event.Label));
               Append (Result, ",""feature"":");
               Append_JSON_String (Result, To_String (Event.Feature));
               Append (Result, ",""background"":"
                       & Boolean_Image (Event.Is_Background) & "}");
            end;

         when Output_Msg =>
            declare
               Output : Unbounded_String;
            begin
               BBT.Control_Protocol.Messages.Decode_Output (Item, Output);
               Append (Result, "{""kind"":""output"",""text"":");
               Append_JSON_String (Result, To_String (Output));
               Append (Result, "}");
            end;

         when Error_Msg =>
            declare
               Message : Unbounded_String;
            begin
               BBT.Control_Protocol.Messages.Decode_Error (Item, Message);
               Append (Result, "{""kind"":""error"",""message"":");
               Append_JSON_String (Result, To_String (Message));
               Append (Result, "}");
            end;

         when others =>
            raise Protocol_Error with "message is not a browser event";
      end case;
      return To_String (Result);
   end Image;

   function Error_Image (Message : String) return String is
      Result : Unbounded_String;
   begin
      Append (Result, "{""kind"":""error"",""message"":");
      Append_JSON_String (Result, Message);
      Append (Result, "}");
      return To_String (Result);
   end Error_Image;

   function State_Image
     (Status   : String;
      Pause    : Boolean;
      Finished : Boolean) return String
   is
      Result : Unbounded_String;
   begin
      Append (Result, "{""kind"":""state"",""status"":");
      Append_JSON_String (Result, Status);
      Append (Result, ",""pause_on_error"":" & Boolean_Image (Pause));
      Append (Result, ",""finished"":" & Boolean_Image (Finished) & "}");
      return To_String (Result);
   end State_Image;

end BBT_Dbg.JSON;
