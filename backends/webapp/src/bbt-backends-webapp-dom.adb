-- -----------------------------------------------------------------------------
-- bbt, the black box tester (https://github.com/LionelDraghi/bbt)
-- SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
-- SPDX-FileCopyrightText: 2026, Lionel Draghi
-- -----------------------------------------------------------------------------

with Ada.Characters.Latin_1;
with Ada.Strings.Unbounded;

with BBT_Backends.Text;

package body BBT.Backends.Webapp.Dom is

   use Ada.Strings.Unbounded;

   Helper : constant String :=
     "var role_of=function(e){"
     & "var r=e.getAttribute('role');"
     & "if(r){return r;}"
     & "var t=e.tagName.toLowerCase();"
     & "switch(t){"
     & "case 'input':return 'textbox';"
     & "case 'li':return 'listitem';"
     & "case 'ul':case 'ol':return 'list';"
     & "case 'a':return 'link';"
     & "case 'h1':case 'h2':case 'h3':case 'h4':case 'h5':case 'h6':"
     & "return 'heading';"
     & "default:return t;}};"
     & "var name_of=function(e){"
     & "var l=e.getAttribute('aria-label');"
     & "if(l!==null){return l;}"
     & "return (e.textContent||'').replace(/\s+/g,' ').trim();};"
     & "var shown=function(e){"
     & "return !e.hasAttribute('hidden')&&e.getClientRects().length>0;};"
     & "var find=function(role,name,root){"
     & "if(root===null){return null;}"
     & "var all=(root||document).querySelectorAll('*');"
     & "for(var i=0;i<all.length;i++){"
     & "var e=all[i];"
     & "if(shown(e)&&role_of(e)===role&&name_of(e)===name){return e;}}"
     & "return null;};";
   --  The prelude of every script: the role mapping (the ARIA role
   --  taxonomy the vocabulary is grounded on, native elements
   --  included), the accessible name (aria-label, else the rendered
   --  text — the two sources of the witness's naming contract), the
   --  visibility test (a hidden or laid-out-away element is not in the
   --  accessibility tree), and the lookup itself.

   Scope_Role : Unbounded_String := Null_Unbounded_String;
   Scope_Name : Unbounded_String := Null_Unbounded_String;
   --  The container of the scope clause of the step being run (cf.
   --  Set_Scope)

   procedure Set_Scope (Role : String; Name : String) is
   begin
      Scope_Role := To_Unbounded_String (BBT_Backends.Text.Normalized (Role));
      Scope_Name := To_Unbounded_String (BBT_Backends.Text.Normalized (Name));
   end Set_Scope;

   procedure Clear_Scope is
   begin
      Scope_Role := Null_Unbounded_String;
      Scope_Name := Null_Unbounded_String;
   end Clear_Scope;

   function Js_Literal (Text : String) return String;

   function Scope_Setup return String is
     (if Scope_Name = Null_Unbounded_String then
         "var bbt_scope;"
      else
         "var bbt_scope=find(" & Js_Literal (To_String (Scope_Role))
         & "," & Js_Literal (To_String (Scope_Name)) & ",document);");
   --  Declares bbt_scope before the script body: the container element
   --  of the step's scope clause, undefined when the step is unscoped

   function Script (Code : String) return String is
     ("return (function(){" & Helper & Scope_Setup & Code & "})();");
   --  The WebDriver script body is a function body: the lookup value is
   --  only returned to the caller by an explicit top-level return.

   function Js_Literal (Text : String) return String is
      Result : Unbounded_String := To_Unbounded_String ("""");
   begin
      for C of Text loop
         case C is
            when '"'    => Append (Result, "\""");
            when '\'    => Append (Result, "\\");
            when Ada.Characters.Latin_1.LF =>
               Append (Result, "\n");
            when Ada.Characters.Latin_1.CR =>
               Append (Result, "\r");
            when Ada.Characters.Latin_1.HT =>
               Append (Result, "\t");
            when others => Append (Result, C);
         end case;
      end loop;
      Append (Result, """");
      return To_String (Result);
   end Js_Literal;

   function Lookup (Role : String; Name : String) return String is
     ("find(" & Js_Literal (BBT_Backends.Text.Normalized (Role))
      & "," & Js_Literal (BBT_Backends.Text.Normalized (Name))
      & ",bbt_scope)");

   function Exists_Script (Role : String; Name : String) return String is
     (Script ("return " & Lookup (Role, Name) & "!==null;"));

   function Mark_Script (Role : String; Name : String) return String is
     (Script
        ("var e=" & Lookup (Role, Name) & ";"
         & "if(e===null){return '';}"
         & "var old=document.querySelectorAll('[data-bbt-target]');"
         & "for(var i=0;i<old.length;i++){"
         & "old[i].removeAttribute('data-bbt-target');}"
         & "e.setAttribute('data-bbt-target','1');"
         & "return 'found';"));

   function Enabled_Script (Role : String; Name : String) return String is
     (Script
        ("var e=" & Lookup (Role, Name) & ";"
         & "if(e===null){return false;}"
         & "if(e.disabled){return false;}"
         & "if(e.getAttribute('aria-disabled')==='true'){return false;}"
         & "return true;"));

   function Text_Script (Role : String; Name : String) return String is
     (Script
        ("var e=" & Lookup (Role, Name) & ";"
         & "if(e===null){return '';}"
         & "return e.innerText||e.textContent||'';"));

   function Selected_Script (Role : String; Name : String) return String is
     (Script
        ("var e=" & Lookup (Role, Name) & ";"
         & "if(e===null){return false;}"
         & "return e.getAttribute('aria-selected')==='true';"));
   --  The state of a choice list item: aria-selected, the property the
   --  vocabulary's `is selected` step is grounded on (G045), read on
   --  the element the role and name resolve.

   function Checked_Script (Role : String; Name : String) return String is
     (Script
        ("var e=" & Lookup (Role, Name) & ";"
         & "if(e===null){return false;}"
         & "return e.getAttribute('aria-checked')==='true';"));
   --  The state of a checkbox: aria-checked, the property the
   --  vocabulary's `is checked` step is grounded on (G045).

   function Child_Count_Script (Role : String; Name : String) return String is
     (Script
        ("var e=" & Lookup (Role, Name) & ";"
         & "if(e===null){return -1;}"
         & "var n=0;"
         & "for(var i=0;i<e.children.length;i++){"
         & "if(shown(e.children[i])){n=n+1;}}"
         & "return n;"));

   function Contains_Widget_Script
     (Role       : String;
      Name       : String;
      Inner_Role : String;
      Inner_Name : String)
      return String
   is
     (Script
        ("var o=" & Lookup (Role, Name) & ";"
         & "if(o===null){return false;}"
         & "var d=o.querySelectorAll('*');"
         & "for(var i=0;i<d.length;i++){"
         & "if(shown(d[i])"
         & "&&role_of(d[i])==="
         & Js_Literal (BBT_Backends.Text.Normalized (Inner_Role))
         & "&&name_of(d[i])==="
         & Js_Literal (BBT_Backends.Text.Normalized (Inner_Name))
         & "){return true;}}"
         & "return false;"));

   function Focused_Is_Script (Role : String; Name : String) return String is
     (Script
        ("var e=document.activeElement;"
         & "if(!e||e===document.body){return false;}"
         & "return role_of(e)===" & Js_Literal (BBT_Backends.Text.Normalized (Role))
         & "&&name_of(e)===" & Js_Literal (BBT_Backends.Text.Normalized (Name)) & ";"));
   --  The focus assertion of G030: the focused element, its role and
   --  its accessible name, compared to the step's. The body element
   --  (the no-focus case) is not a widget.

   function Value_Script (Role : String; Name : String) return String is
     (Script
        ("var e=" & Lookup (Role, Name) & ";"
         & "if(e===null||e.value===undefined){return '';}"
         & "return e.value;"));

   function Set_Value_Script
     (Role : String; Name : String; Value : String) return String
   is
     (Script
        ("var e=" & Lookup (Role, Name) & ";"
         & "if(e===null){return false;}"
         & "e.value=" & Js_Literal (Value) & ";"
         & "e.dispatchEvent(new Event('input',{bubbles:true}));"
         & "return true;"));

   function Step_Script
     (Role : String; Name : String; Up : Boolean) return String
   is
     (Script
        ("var e=" & Lookup (Role, Name) & ";"
         & "if(e===null){return false;}"
         & "e.focus();"
         & (if Up then "if(e.stepUp){e.stepUp();}"
                       else "if(e.stepDown){e.stepDown();}")
         & "else{var v=parseInt(e.getAttribute('aria-valuenow')||'0',10);"
         & "e.setAttribute('aria-valuenow',String(v"
         & (if Up then "+1" else "-1") & "));}"
         & "e.dispatchEvent(new Event('input',{bubbles:true}));"
         & "return true;"));
   --  The G090 semantic stepping on the web: the widget's own
   --  arithmetic — its stepUp/stepDown, the step size and the clamp
   --  being the widget's — with the input event a real move raises.
   --  An element with neither a step method nor an aria-valuenow
   --  answers false.

   function Window_Text_Script return String is
     (Script ("return (document.body&&document.body.innerText)||'';"));

   function Ready_Script return String is
     (Script ("return document.readyState==='complete';"));

end BBT.Backends.Webapp.Dom;
