--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

package body BBT.Control_Protocol.Messages is

   procedure Check_Item (Item : Frame; Expected : Message_Kind) is
   begin
      if Item.Header.Version /= Protocol_Version then
         raise Protocol_Error with "unsupported protocol version";
      end if;
      if Item.Header.Kind /= Expected then
         raise Protocol_Error with "unexpected message kind";
      end if;
      if Item.Header.Payload_Length
        /= U64 (Ada.Strings.Unbounded.Length (Item.Payload))
      then
         raise Protocol_Error with "inconsistent payload length";
      end if;
   end Check_Item;

   procedure Finish_Frame
     (Item : out Frame;
      Kind : Message_Kind;
      W    : Field_Writer)
   is
      Text : constant String := Payload (W);
   begin
      Item.Header := (Version        => Protocol_Version,
                      Kind           => Kind,
                      Payload_Length => U64 (Text'Length));
      Item.Payload := Ada.Strings.Unbounded.To_Unbounded_String (Text);
   end Finish_Frame;

   procedure Check_Count (R : Field_Reader; Count : U64) is
   begin
      if Count > Max_Collection_Count
        or else Count > U64 (Remaining (R)) / 8
      then
         raise Protocol_Error with "invalid collection count";
      end if;
   end Check_Count;

   procedure Require_End (R : Field_Reader) is
   begin
      if not At_End (R) then
         raise Protocol_Error with "trailing payload bytes";
      end if;
   end Require_End;

   function Code_Of (Kind : Event_Kind) return U16 is
   begin
      case Kind is
         when Execution_Started => return 1;
         when Before_File => return 2;
         when Before_Feature => return 3;
         when Before_Scenario => return 4;
         when Before_Step => return 5;
         when After_Step => return 6;
         when Execution_Finished => return 7;
      end case;
   end Code_Of;

   function Event_From_Code (Code : U16) return Event_Kind is
   begin
      case Code is
         when 1 => return Execution_Started;
         when 2 => return Before_File;
         when 3 => return Before_Feature;
         when 4 => return Before_Scenario;
         when 5 => return Before_Step;
         when 6 => return After_Step;
         when 7 => return Execution_Finished;
         when others => raise Protocol_Error with "unknown event kind";
      end case;
   end Event_From_Code;

   function Code_Of (To : Scope) return U16 is
   begin
      case To is
         when Next_Step => return 1;
         when Next_Scenario => return 2;
         when Next_Feature => return 3;
         when Next_File => return 4;
      end case;
   end Code_Of;

   function Scope_From_Code (Code : U16) return Scope is
   begin
      case Code is
         when 1 => return Next_Step;
         when 2 => return Next_Scenario;
         when 3 => return Next_Feature;
         when 4 => return Next_File;
         when others => raise Protocol_Error with "unknown continue scope";
      end case;
   end Scope_From_Code;

   procedure Encode_Handshake (Item : out Frame; Token : String) is
      W : Field_Writer;
   begin
      if not Valid_Token (Token) then
         raise Protocol_Error with "invalid session token";
      end if;
      Initialize (W);
      Put_Field (W, Token);
      Finish_Frame (Item, Handshake_Msg, W);
   end Encode_Handshake;

   procedure Decode_Handshake
     (Item : Frame; Token : out Ada.Strings.Unbounded.Unbounded_String)
   is
      R : Field_Reader;
   begin
      Check_Item (Item, Handshake_Msg);
      Initialize (R, Ada.Strings.Unbounded.To_String (Item.Payload));
      Token := Ada.Strings.Unbounded.To_Unbounded_String (Get_Field (R));
      Require_End (R);
      if not Valid_Token (Ada.Strings.Unbounded.To_String (Token)) then
         raise Protocol_Error with "invalid session token";
      end if;
   end Decode_Handshake;

   procedure Encode_Source (Item : out Frame; Source : Source_Data) is
      W : Field_Writer;
   begin
      Initialize (W);
      Put_Field (W, Ada.Strings.Unbounded.To_String (Source.File_Name));
      Put_U64 (W, U64 (Source.Lines.Length));
      for Line of Source.Lines loop
         Put_Field (W, Ada.Strings.Unbounded.To_String (Line));
      end loop;
      Finish_Frame (Item, Source_Msg, W);
   end Encode_Source;

   procedure Decode_Source (Item : Frame; Source : out Source_Data) is
      R     : Field_Reader;
      Count : U64;
   begin
      Check_Item (Item, Source_Msg);
      Source.File_Name := Ada.Strings.Unbounded.Null_Unbounded_String;
      Source.Lines := String_Lists.Empty_Vector;
      Initialize (R, Ada.Strings.Unbounded.To_String (Item.Payload));
      Source.File_Name :=
        Ada.Strings.Unbounded.To_Unbounded_String (Get_Field (R));
      Count := Get_U64 (R);
      Check_Count (R, Count);
      for J in 1 .. Natural (Count) loop
         Source.Lines.Append
           (Ada.Strings.Unbounded.To_Unbounded_String (Get_Field (R)));
      end loop;
      Require_End (R);
   end Decode_Source;

   procedure Encode_Event (Item : out Frame; Event : Event_Data) is
      W : Field_Writer;
   begin
      Initialize (W);
      Put_U16 (W, Code_Of (Event.Kind));
      Put_Field (W, Ada.Strings.Unbounded.To_String (Event.Location.File));
      Put_U64 (W, Event.Location.Line);
      Put_U64 (W, Event.Location.Column);
      Put_Bool (W, Event.Failed);
      Put_Field (W, Ada.Strings.Unbounded.To_String (Event.Label));
      Put_Field (W, Ada.Strings.Unbounded.To_String (Event.Feature));
      Put_Bool (W, Event.Is_Background);
      Finish_Frame (Item, Event_Msg, W);
   end Encode_Event;

   procedure Decode_Event (Item : Frame; Event : out Event_Data) is
      R : Field_Reader;
   begin
      Check_Item (Item, Event_Msg);
      Initialize (R, Ada.Strings.Unbounded.To_String (Item.Payload));
      Event.Kind := Event_From_Code (Get_U16 (R));
      Event.Location.File :=
        Ada.Strings.Unbounded.To_Unbounded_String (Get_Field (R));
      Event.Location.Line := Get_U64 (R);
      Event.Location.Column := Get_U64 (R);
      Event.Failed := Get_Bool (R);
      Event.Label :=
        Ada.Strings.Unbounded.To_Unbounded_String (Get_Field (R));
      Event.Feature :=
        Ada.Strings.Unbounded.To_Unbounded_String (Get_Field (R));
      Event.Is_Background := Get_Bool (R);
      Require_End (R);
   end Decode_Event;

   procedure Encode_Output (Item : out Frame; Output : String) is
      W : Field_Writer;
   begin
      Initialize (W);
      Put_Field (W, Output);
      Finish_Frame (Item, Output_Msg, W);
   end Encode_Output;

   procedure Decode_Output
     (Item : Frame; Output : out Ada.Strings.Unbounded.Unbounded_String)
   is
      R : Field_Reader;
   begin
      Check_Item (Item, Output_Msg);
      Initialize (R, Ada.Strings.Unbounded.To_String (Item.Payload));
      Output := Ada.Strings.Unbounded.To_Unbounded_String (Get_Field (R));
      Require_End (R);
   end Decode_Output;

   procedure Encode_Continue (Item : out Frame; To : Scope) is
      W : Field_Writer;
   begin
      Initialize (W);
      Put_U16 (W, Code_Of (To));
      Finish_Frame (Item, Continue_Msg, W);
   end Encode_Continue;

   procedure Decode_Continue (Item : Frame; To : out Scope) is
      R : Field_Reader;
   begin
      Check_Item (Item, Continue_Msg);
      Initialize (R, Ada.Strings.Unbounded.To_String (Item.Payload));
      To := Scope_From_Code (Get_U16 (R));
      Require_End (R);
   end Decode_Continue;

   procedure Encode_Empty (Item : out Frame; Kind : Message_Kind) is
      W : Field_Writer;
   begin
      Initialize (W);
      Finish_Frame (Item, Kind, W);
   end Encode_Empty;

   procedure Decode_Empty (Item : Frame; Expected : Message_Kind) is
      R : Field_Reader;
   begin
      Check_Item (Item, Expected);
      Initialize (R, Ada.Strings.Unbounded.To_String (Item.Payload));
      Require_End (R);
   end Decode_Empty;

   procedure Encode_Pause (Item : out Frame; On : Boolean) is
      W : Field_Writer;
   begin
      Initialize (W);
      Put_Bool (W, On);
      Finish_Frame (Item, Pause_On_Error_Msg, W);
   end Encode_Pause;

   procedure Decode_Pause (Item : Frame; On : out Boolean) is
      R : Field_Reader;
   begin
      Check_Item (Item, Pause_On_Error_Msg);
      Initialize (R, Ada.Strings.Unbounded.To_String (Item.Payload));
      On := Get_Bool (R);
      Require_End (R);
   end Decode_Pause;

   procedure Encode_Error (Item : out Frame; Message : String) is
      W : Field_Writer;
   begin
      Initialize (W);
      Put_Field (W, Message);
      Finish_Frame (Item, Error_Msg, W);
   end Encode_Error;

   procedure Decode_Error
     (Item : Frame; Message : out Ada.Strings.Unbounded.Unbounded_String)
   is
      R : Field_Reader;
   begin
      Check_Item (Item, Error_Msg);
      Initialize (R, Ada.Strings.Unbounded.To_String (Item.Payload));
      Message := Ada.Strings.Unbounded.To_Unbounded_String (Get_Field (R));
      Require_End (R);
   end Decode_Error;

   procedure Encode_Scenario (W : in out Field_Writer; S : Scenario_Info) is
   begin
      Put_Field (W, Ada.Strings.Unbounded.To_String (S.Name));
      Put_U64 (W, S.Line);
   end Encode_Scenario;

   procedure Decode_Scenario
     (R : in out Field_Reader; S : out Scenario_Info)
   is
   begin
      S.Name := Ada.Strings.Unbounded.To_Unbounded_String (Get_Field (R));
      S.Line := Get_U64 (R);
   end Decode_Scenario;

   procedure Encode_Scenarios
     (W : in out Field_Writer; List : Scenario_List)
   is
   begin
      Put_U64 (W, U64 (List.Length));
      for S of List loop
         Encode_Scenario (W, S);
      end loop;
   end Encode_Scenarios;

   procedure Decode_Scenarios
     (R : in out Field_Reader; List : out Scenario_List)
   is
      Count : constant U64 := Get_U64 (R);
   begin
      Check_Count (R, Count);
      List := Scenario_Lists.Empty_Vector;
      for J in 1 .. Natural (Count) loop
         declare
            S : Scenario_Info;
         begin
            Decode_Scenario (R, S);
            List.Append (S);
         end;
      end loop;
   end Decode_Scenarios;

   procedure Encode_Feature (W : in out Field_Writer; F : Feature_Info) is
   begin
      Put_Field (W, Ada.Strings.Unbounded.To_String (F.Name));
      Put_U64 (W, F.Line);
      Encode_Scenarios (W, F.Scenarios);
   end Encode_Feature;

   procedure Decode_Feature
     (R : in out Field_Reader; F : out Feature_Info)
   is
   begin
      F.Name := Ada.Strings.Unbounded.To_Unbounded_String (Get_Field (R));
      F.Line := Get_U64 (R);
      Decode_Scenarios (R, F.Scenarios);
   end Decode_Feature;

   procedure Encode_Document
     (W : in out Field_Writer; D : Document_Info)
   is
   begin
      Put_Field (W, Ada.Strings.Unbounded.To_String (D.Name));
      Put_U64 (W, D.Line);
      Encode_Scenarios (W, D.Direct_Scenarios);
      Put_U64 (W, U64 (D.Features.Length));
      for F of D.Features loop
         Encode_Feature (W, F);
      end loop;
   end Encode_Document;

   procedure Decode_Document
     (R : in out Field_Reader; D : out Document_Info)
   is
      Count : U64;
   begin
      D.Name := Ada.Strings.Unbounded.To_Unbounded_String (Get_Field (R));
      D.Line := Get_U64 (R);
      Decode_Scenarios (R, D.Direct_Scenarios);
      Count := Get_U64 (R);
      Check_Count (R, Count);
      D.Features := Feature_Lists.Empty_Vector;
      for J in 1 .. Natural (Count) loop
         declare
            F : Feature_Info;
         begin
            Decode_Feature (R, F);
            D.Features.Append (F);
         end;
      end loop;
   end Decode_Document;

   procedure Encode_Model (Item : out Frame; Model : Model_Data) is
      W : Field_Writer;
   begin
      Initialize (W);
      Put_U64 (W, Model.Total_Steps);
      Put_U64 (W, U64 (Model.Documents.Length));
      for D of Model.Documents loop
         Encode_Document (W, D);
      end loop;
      Finish_Frame (Item, Model_Msg, W);
   end Encode_Model;

   procedure Decode_Model (Item : Frame; Model : out Model_Data) is
      R     : Field_Reader;
      Count : U64;
   begin
      Check_Item (Item, Model_Msg);
      Initialize (R, Ada.Strings.Unbounded.To_String (Item.Payload));
      Model.Total_Steps := Get_U64 (R);
      Count := Get_U64 (R);
      Check_Count (R, Count);
      Model.Documents := Document_Lists.Empty_Vector;
      for J in 1 .. Natural (Count) loop
         declare
            D : Document_Info;
         begin
            Decode_Document (R, D);
            Model.Documents.Append (D);
         end;
      end loop;
      Require_End (R);
   end Decode_Model;

end BBT.Control_Protocol.Messages;
