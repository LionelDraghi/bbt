-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026 Lionel Draghi
-- -----------------------------------------------------------------------------

separate (BBT.Scenarios.Steps)

--  GUI rule set initialization, cf. docs/proposed/gui_vocabulary.md.
--  GUI rules and keywords are registered here, after the CLI ones,
--  through the same registry (The_Rules) and the same keyword
--  registration mechanism (Lexer.Register_Keyword) as the CLI rule
--  set. Empty as long as the GUI vocabulary is not implemented.
procedure Initialize_GUI_Grammar is

   --  The GUI rule set keywords. Only registered here, like the rule
   --  set, so that they never perturb the CLI processing: the CLI
   --  sentences never contain a bare "window", "button"... keyword.
   procedure Register_Keywords is
   begin
      Lexer.Register_Keyword ("window");
      Lexer.Register_Keyword ("appears");
      Lexer.Register_Keyword ("button");
      Lexer.Register_Keyword ("textbox");
      Lexer.Register_Keyword ("checkbox");
      Lexer.Register_Keyword ("dialog");
      Lexer.Register_Keyword ("menubar");
      Lexer.Register_Keyword ("menu");
      Lexer.Register_Keyword ("menuitem");
      Lexer.Register_Keyword ("status");
      Lexer.Register_Keyword ("press");
      Lexer.Register_Keyword ("close");
      Lexer.Register_Keyword ("select");
      Lexer.Register_Keyword ("focus");
      Lexer.Register_Keyword ("key");
      Lexer.Register_Keyword ("eventually");
      Lexer.Register_Keyword ("enabled");
      Lexer.Register_Keyword ("disabled");
      Lexer.Register_Keyword ("into");
      Lexer.Register_Keyword ("list");
      Lexer.Register_Keyword ("listitem");
      Lexer.Register_Keyword ("listbox");
      Lexer.Register_Keyword ("option");
      Lexer.Register_Keyword ("slider");
      Lexer.Register_Keyword ("region");
      Lexer.Register_Keyword ("in");
      Lexer.Register_Keyword ("spinbutton");
      Lexer.Register_Keyword ("increment");
      Lexer.Register_Keyword ("decrement");
      Lexer.Register_Keyword ("set");
      Lexer.Register_Keyword ("to");
      Lexer.Register_Keyword ("selected");
      Lexer.Register_Keyword ("checked");
      Lexer.Register_Keyword ("empty");
      Lexer.Register_Keyword ("has");
      Lexer.Register_Keyword ("items");
      Lexer.Register_Keyword ("item");
   end Register_Keywords;

begin
   Register_Keywords;
   Current_Set := GUI_Set;
   --  GUI checks, Then steps
   Set ([Then_P], No_SA, Window_Subj, Appears, No_Object,
        GUI_Window_Appears, "a window appears / a `title` window appears");
   Set ([Then_P], No_SA, No_Subject, Is_V, Obj_Window_Name,
        GUI_Window_Appears, "there is a window named `title`");

   Set ([Then_P], No_SA, No_Subject, Appears, No_Object,
        GUI_Dialog_Appears, "a `name` dialog eventually appears");
   --  The G025 bounded wait: the dialog name comes from the code span
   --  before the role word, the wait is the rule's semantics — the
   --  harness deadline, not a fixed sleep.
   Set ([Then_P], No_SA, No_Subject, Is_V, Obj_Widget_Name,
        GUI_Widget_Exists, "there is a `role` named `name`");

   Set ([Then_P], No_SA, No_Subject, Is_V, Obj_Widget_State,
        GUI_Widget_State,
        "the `name` `role` is enabled / disabled / selected / checked");

   Set ([Then_P], No_SA, No_Subject, Contains, Obj_Text,
        GUI_Widget_Contains, "the `name` `role` contains `text`");
   Set ([Then_P], No_SA, No_Subject, Contains, Obj_Widget_Name,
        GUI_Widget_Contains_Widget,
        "the `Bass` region contains the `Volume` slider");
   --  The container step: the composition a designer drew, region by
   --  region — the named section (a `region`) holds the named widget
   --  (its role word after the verb). The container scopes the lookup,
   --  which is what lets two channels carry the same control names.
   Set ([Then_P], No_SA, No_Subject, Is_V, Obj_Widget_Empty,
        GUI_Widget_Empty, "the `name` `role` is empty");

   Set ([Then_P], No_SA, No_Subject, Has_V, Obj_Widget_Count,
        GUI_Widget_Item_Count,
        "the `name` `role` has `<n>` items");

   --  GUI actions & window checks
   Set ([Then_P], No_SA, Window_Subj, Contains, Obj_Text,
        GUI_Window_Contains, "the window contains `text`");

   Set ([When_P], No_SA, No_Subject, Press, Obj_Text,
        GUI_Press_Widget, "I press the `name` `role`");
   Set ([When_P, Then_P], No_SA, No_Subject, Set_V, Obj_Text,
        GUI_Set_Value,
        "I set the `name` `role` to `value`");
   --  The G085 value set on a valued widget: the first code span is
   --  the widget name, the role word is its role, the last one the
   --  value to set. The set is semantic (the backend's Value
   --  interface set, the ARIA aria-valuenow of the element), never an
   --  injected drag or key sequence. Both phases, like close: an
   --  "And" continuation carries the phase of the step before it, so
   --  a chain "When ... / Then ... / And I set ..." resolves in the
   --  Then phase.

   Set ([When_P, Then_P], No_SA, No_Subject, Increment_V, Obj_Text,
        GUI_Increment_Widget,
        "I increment the `name` spinbutton");
   --  The G090 spinbutton step: one step of the widget's own
   --  arithmetic, its step size on its adjustment — the scenario
   --  states the intent, the widget owns the value.

   Set ([When_P, Then_P], No_SA, No_Subject, Decrement_V, Obj_Text,
        GUI_Decrement_Widget,
        "I decrement the `name` spinbutton");
   --  The symmetric decrement, same feature number (G090), symmetric
   --  wording: the open question of the proposal, settled as one
   --  vocabulary entry with both forms.

   Set ([When_P, Then_P], No_SA, No_Subject, Close, Obj_Window_Name,
        GUI_Close_Window,
        "I close the window / the `title` window");
   Set ([When_P], No_SA, No_Subject, Type_Text, Obj_Widget_Name,
        GUI_Type_Into, "I type `text` into the `name` textbox");
   Set ([When_P, Then_P], No_SA, No_Subject, Enter_Text, Obj_Widget_Name,
        GUI_Enter_Into, "I enter `text` into the `name` textbox");

end Initialize_GUI_Grammar;
