--  ----------------------------------------------------------------------------
--  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
--  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
--  SPDX-FileCopyrightText: 2026, Lionel Draghi
--  ----------------------------------------------------------------------------

with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;
with BBT.Control_Protocol.Frames;
with GNAT.Sockets;

package BBT_Dbg.Session is

   type Event_Record is record
      Id   : Positive := 1;
      Data : Ada.Strings.Unbounded.Unbounded_String;
   end record;

   package Event_Lists is new Ada.Containers.Vectors
     (Index_Type => Positive, Element_Type => Event_Record);
   subtype Event_List is Event_Lists.Vector;

   procedure Open_Engine (Socket : GNAT.Sockets.Socket_Type);
   procedure Publish (Item : BBT.Control_Protocol.Frames.Frame);
   procedure Publish_Error (Message : String);
   procedure Send_Command
     (Item   : BBT.Control_Protocol.Frames.Frame;
      Status : String);

   procedure Open_Client
     (Socket     : GNAT.Sockets.Socket_Type;
      Generation : out Positive);
   function Events_After
     (Last       : Natural;
      Generation : Positive) return Event_List;
   function Is_Current (Generation : Positive) return Boolean;
   procedure Client_Closed (Generation : Positive);
   procedure Release_If_Closed (Generation : Positive);

   procedure Engine_Closed;
   function Done return Boolean;
   procedure Shutdown;

end BBT_Dbg.Session;
