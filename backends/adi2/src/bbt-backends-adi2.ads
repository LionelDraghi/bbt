-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026, Lionel Draghi
-- -----------------------------------------------------------------------------

--  Adi2 GUI backend: the witness application is an Ada 2022 program
--  built on the Adi2 toolkit, observed and driven through Adi2's own
--  development bridge (Adi.MCP) over file IPC (cf. the Bridge child,
--  and docs/backends.md).
--
--  Correlation is by process id, and by construction: the runner
--  spawns the application binary itself, so the spawned pid names the
--  bridge session. A session that never appears names a probe-less
--  build (validation and release profiles compile Adi2's no-op stub),
--  reported as such, never as a missing window.
--
--  Mapping conventions — the bridge serializes one text field per
--  widget and no accessible-name channel (the probe audit recorded
--  it), so role and name derive from what it does serialize:
--  - role: the widget kind, by family — a button is one, a text input
--    is a textbox, a list box a list (`listbox` too: the choice list
--    of G050 is the same widget), a row label inside a list box a
--    listitem (structure stands in for the arrow relation AT-SPI
--    gives), and an `option` the same row label;
--  - name: the widget's own text when it carries one (a button is what
--    it displays), and otherwise the text of the label that
--    immediately precedes it in tree order — the Adi2 counterpart of
--    the toolkit's mnemonic widget, the convention the prototype
--    measured, which names the fields and the two lists alike (a
--    container's own label is painted inside its clipped content box,
--    so it cannot also serve as a visible header);
--  - window title: the root widget's label, the one name-carrying
--    channel the bridge exposes for a container;
--  - enabled state: the serialized disabled state;
--  - selection: the serialized selected state of the row;
--  - dialog: an Adi2 dialog is an overlay, painted above the root
--    widget tree and never a child of it, and the bridge serializes
--    the overlay trees apart; the snapshot reads them with the root
--    tree, so the `dialog` word resolves on the dialog widget kind,
--    named by the title text it carries (cf. G015 and the Mixer
--    witness, whose confirmation is one).
--
--  Injection levels, per the interface contract: Type_Into sets the
--  field value through the bridge's set_text (a semantic value set);
--  Enter_Into adds the field commit, the Return key injected into the
--  focused field; Press_Widget clicks the widget centre through the
--  toolkit's ordinary dispatch pipeline.

package BBT.Backends.Adi2 is

   Backend_Kind : constant String := "adi2";

   type Adi2_Backend is new Backend with null record;
   --  The concrete backend registered by the bbt_adi2 main. Its state
   --  (the spawned process, the session directory, the last snapshot)
   --  lives in the body: the backend operates as one instance,
   --  registered once at startup.

   overriding procedure Launch
     (The_Backend : in out Adi2_Backend; Binary_Path : String);
   --  Spawns the application binary, then waits for its bridge
   --  session ("ready" sentinel) within the harness deadline

   overriding procedure Shutdown (The_Backend : in out Adi2_Backend);
   --  Kills the launched application, if any

   overriding function Window_Appears
     (The_Backend : Adi2_Backend; Expected_Title : String := "")
      return Boolean;
   --  The application's root widget is up and visible; the named form
   --  also requires its serialized text to be the expected title

   overriding function Observed_Title
     (The_Backend : Adi2_Backend) return String;
   --  The text of the last root snapshot, for the failure diagnostic

   overriding function Window_Contains
     (The_Backend : Adi2_Backend; Expected : String) return Boolean;
   --  Some rendered text of the visible widget tree contains Expected
   --  (case insensitive, as the bridge's own non-exact search)

   overriding function Widget_Named
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean;
   --  A visible widget of that role and name exists (the naming
   --  conventions above)

   overriding function Widget_Enabled
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean;
   --  The named widget exists and is not disabled. Not found reads
   --  False: the existence check is the preceding scenario step

   overriding function Widget_Selected
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean;
   --  The named widget exists and carries the toolkit's selected state
   --  (G045): the chosen row of a list box. Not found reads False

   overriding function Widget_Checked
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean;
   --  The named widget exists and carries the toolkit's checked state
   --  (G045): the checked checkbox the bridge reports. Not found reads
   --  False

   overriding function Press_Widget
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean;
   --  Clicks the named widget's centre through the toolkit's ordinary
   --  dispatch pipeline, then reports whether the bridge accepted it

   overriding function Widget_Contains
     (The_Backend : Adi2_Backend; Role, Name, Expected : String)
      return Boolean;
   --  The rendered text of the named widget subtree contains Expected
   --  (list content checks, G080)

   overriding function Widget_Is_Empty
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean;
   --  The named container widget holds no child

   overriding function Widget_Value_Is_Empty
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean;
   --  The named field holds no text: the bridge's own Text member,
   --  not the label overlay (the field family of the is empty
   --  semantics, G080)

   overriding function Widget_Item_Count
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Natural;
   --  The number of children of the named container widget (G080)

   overriding function Widget_Contains_Widget
     (The_Backend : Adi2_Backend;
      Role        : String;
      Name        : String;
      Inner_Role  : String;
      Inner_Name  : String)
      return Boolean;
   --  The named container holds the named widget below its path in
   --  the bridge's flattened tree (the composition step's region-scoped
   --  lookup)

   overriding procedure Set_Scope
     (The_Backend : in out Adi2_Backend; Role : String; Name : String);
   --  Restricts the lookups of the next step to the subtree of the
   --  named container in the bridge's tree (the `in the ``Treble``
   --  region` clause)

   overriding procedure Clear_Scope (The_Backend : in out Adi2_Backend);
   --  Back to the whole tree

   overriding procedure Type_Into
     (The_Backend : in out Adi2_Backend;
      Role        : String;
      Name        : String;
      Text        : String);
   --  Sets the named field's value through the bridge's set_text, a
   --  semantic value set with no validation; raises
   --  No_Backend_Available when the field is not reachable

   overriding procedure Enter_Into
     (The_Backend : in out Adi2_Backend;
      Role        : String;
      Name        : String;
      Text        : String);
   --  The Type_Into value set, then the field commit: the Return key
   --  injected into the focused field. Raises No_Backend_Available
   --  when the field is not reachable or the commit is not accepted

   overriding procedure Set_Value
     (The_Backend : in out Adi2_Backend;
      Role        : String;
      Name        : String;
      Value       : String);
   --  Not representable: the Adi2 bridge serializes one text per
   --  widget and the disabled/selected states, no value — a valued
   --  widget (slider, spinbutton) carries nothing a scenario could
   --  set (cf. the Mixer witness constraints). Always raises
   --  No_Backend_Available.

   overriding function Increment_Widget
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean;
   --  Not representable: the bridge serializes no value, so a valued
   --  widget carries nothing a scenario could step (cf. the Mixer
   --  witness constraints). Always False.

   overriding function Decrement_Widget
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean;
   --  Not representable, symmetric. Always False.

   overriding function Close_Window
     (The_Backend : Adi2_Backend; Title : String := "")
      return Boolean;
   --  Asks the application to close through the bridge's quit command
   --  (its own close path), waits for it to go, and falls back to the
   --  process-level close. The title is not used: the bridge exposes
   --  one window per application, so the named and unnamed forms mean
   --  the same

   overriding function Focused_Widget_Is
     (The_Backend : Adi2_Backend; Role : String; Name : String)
      return Boolean;
   --  The G030 focus assertion: the bridge's get_focus names the
   --  focused widget, whose path is then resolved in the widget tree
   --  snapshot — so that the focused widget is named and roled exactly
   --  as the other steps name it

   overriding procedure Press_Key
     (The_Backend : in out Adi2_Backend; Keys : String);
   --  The G060/G105 key press: the named key through the bridge's
   --  send_keys, injected into the widget holding the focus — a real
   --  key event, the application reacting the way it reacts to its
   --  user's keys. A single letter or digit goes through as text
   --  input. Raises No_Backend_Available on a modifier combination
   --  (the bridge injects no modifier) and on a key name it cannot
   --  send

   Registered : aliased Adi2_Backend;
   --  The singleton backend instance: the bbt_adi2 main sets
   --  BBT.Backends.Selected to Registered'Access at startup, before
   --  running the driver

end BBT.Backends.Adi2;
