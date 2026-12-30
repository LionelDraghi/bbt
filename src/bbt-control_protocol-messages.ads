--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.Strings.Unbounded;
with BBT.Control_Protocol.Frames;

package BBT.Control_Protocol.Messages is
   use BBT.Control_Protocol.Frames;

   procedure Encode_Handshake (Item : out Frame; Token : String);
   procedure Decode_Handshake
     (Item : Frame; Token : out Ada.Strings.Unbounded.Unbounded_String);

   procedure Encode_Source (Item : out Frame; Source : Source_Data);
   procedure Decode_Source (Item : Frame; Source : out Source_Data);

   procedure Encode_Event (Item : out Frame; Event : Event_Data);
   procedure Decode_Event (Item : Frame; Event : out Event_Data);

   procedure Encode_Output (Item : out Frame; Output : String);
   procedure Decode_Output
     (Item : Frame; Output : out Ada.Strings.Unbounded.Unbounded_String);

   procedure Encode_Continue (Item : out Frame; To : Scope);
   procedure Decode_Continue (Item : Frame; To : out Scope);

   procedure Encode_Empty (Item : out Frame; Kind : Message_Kind);
   procedure Decode_Empty (Item : Frame; Expected : Message_Kind);

   procedure Encode_Pause (Item : out Frame; On : Boolean);
   procedure Decode_Pause (Item : Frame; On : out Boolean);

   procedure Encode_Error (Item : out Frame; Message : String);
   procedure Decode_Error
     (Item : Frame; Message : out Ada.Strings.Unbounded.Unbounded_String);

   procedure Encode_Model (Item : out Frame; Model : Model_Data);
   procedure Decode_Model (Item : Frame; Model : out Model_Data);

end BBT.Control_Protocol.Messages;
