/* bbt debugger static client (app.js).
   Replaces the Gnoga boot glue (js/boot.js, no longer referenced by
   boot.html) with a plain SSE + POST transport against the
   GNAT.Sockets debugger server:

   - the page is served at http://127.0.0.1:<port>/<token>/ and this
     script runs from the static layout in boot.html;
   - the event stream is new EventSource('events'), relative to the
     page URL; every message is a 'bbt' named event with an id and
     JSON data (source, model, event, output, error, state kinds);
   - commands are same-origin fetch POSTs to 'command/<scope>',
     relative to the page URL;
   - numeric event ids at or below the last processed one are
     ignored, so the automatic reconnect replay never duplicates
     output; one full replay rebuilds the whole client state from
     the history.

   Protocol strings use a byte-preserving encoding: every non-ASCII
   input byte was emitted as a JSON \u00XX escape, so each JS char
   code is one original byte. decode() copies charCodeAt(i) & 255
   into a Uint8Array and applies TextDecoder('utf-8'), which
   preserves UTF-8 and arbitrary bytes. Property names are ordinary
   ASCII and are not decoded.

   All protocol strings reach the DOM through textContent / DOM
   nodes, never innerHTML. The Markdown / Mermaid rendering, the
   step and failure highlighting and the tree position alias live in
   page.js, driven through its window.bbt_page entry points. */

(function () {
   'use strict';

   /* ------------------------------------------------------------------ */
   /*  Byte-preserving protocol string decoding                           */
   /* ------------------------------------------------------------------ */

   var utf8 = new TextDecoder ('utf-8');

   function decode (s) {
      if (typeof s !== 'string') { return s; }
      var bytes = new Uint8Array (s.length);
      for (var i = 0; i < s.length; i++) {
         bytes[i] = s.charCodeAt (i) & 255;
      }
      return utf8.decode (bytes);
   }

   /* ------------------------------------------------------------------ */
   /*  File name normalization, same idea as the server's Norm:          */
   /*  separator folding and, on Windows only, case folding, so that     */
   /*  the model names, the event locations and the source store keys    */
   /*  all hit the same entries.                                         */
   /* ------------------------------------------------------------------ */

   var on_windows = /Win/.test (navigator.platform || navigator.userAgent || '');

   function norm (s) {
      var r = String (s).replace (/\\/g, '/');
      return on_windows ? r.toLowerCase () : r;
   }

   /* ------------------------------------------------------------------ */
   /*  page.js entry points (rendering, highlighting, tree alias).       */
   /*  page.js is loaded just before this script; the no-op fallbacks    */
   /*  only cover a failed page.js load.                                 */
   /* ------------------------------------------------------------------ */

   var page = window.bbt_page || {};
   ['render_content', 'render_mermaid', 'highlight_line', 'pos_alias',
    'center_line', 'line_element'].forEach (function (k) {
      if (typeof page[k] !== 'function') { page[k] = function () {}; }
   });

   /* ------------------------------------------------------------------ */
   /*  Client state, rebuilt from the replayed history.                  */
   /* ------------------------------------------------------------------ */

   var state = {
      last_id : 0,              // last processed SSE event id
      sources : {},             // norm(file) -> { name, lines[] }
      cur_file : null,          // norm key of the displayed file
      total_steps : 0,          // from the model message
      steps_done : 0,           // non-background after_step events
      bc : { file : '', feature : '', scen : '' },   // breadcrumb
      pos : { file : '', line : 0, hl : false, fail : false },
      //  The saved run position: location file and line, and which
      //  highlight the position carries. User tree selections never
      //  touch it.
      pause_on_error : true,    // mirror of the runtime switch
      finished_mode : false,    // Finish/keep-going mode (state.finished)
      run_finished : false,     // execution_finished seen
      auto_expand : true,
      tree_built : false,
      programmatic : false,     // guards the tree changed handler
      node_info : {},           // node id -> { file, line }
      doc_node : {},            // norm(file) -> document node id
      line_index : {}           // norm(file) -> sorted [{ line, id }]
   };

   /* ------------------------------------------------------------------ */
   /*  Small DOM helpers                                                  */
   /* ------------------------------------------------------------------ */

   function el (id) { return document.getElementById (id); }

   function set_status (text) {
      el ('run_status').textContent = text;
   }

   function update_locbar () {
      var parts = [];
      if (state.bc.file)    { parts.push (state.bc.file); }
      if (state.bc.feature) { parts.push (state.bc.feature); }
      if (state.bc.scen)    { parts.push (state.bc.scen); }
      el ('loc').textContent = parts.join (' > ');
   }

   function update_progress () {
      var done = state.steps_done;
      var total = state.total_steps;
      var pct = total > 0 ? Math.floor (100 * done / total) : 0;
      el ('progress_fill').style.width = pct + '%';
      el ('progress_text').textContent =
         total > 0 ? done + ' / ' + total + ' steps' : '0 steps';
   }

   function term_line (text, is_error) {
      var term = el ('terminal');
      var div = document.createElement ('div');
      div.className = is_error ? 'tline terr' : 'tline';
      div.textContent = text;
      term.appendChild (div);
      term.scrollTop = term.scrollHeight;
   }

   function update_stop_toggle () {
      var b = el ('stop_toggle');
      b.textContent = 'Stop on error: ' + (state.pause_on_error ? 'ON' : 'OFF');
      b.classList.toggle ('on', state.pause_on_error);
      b.classList.toggle ('off', !state.pause_on_error);
   }

   function update_auto_expand_toggle () {
      var b = el ('auto_expand');
      b.textContent = 'Auto expand: ' + (state.auto_expand ? 'ON' : 'OFF');
      b.classList.toggle ('on', state.auto_expand);
      b.classList.toggle ('off', !state.auto_expand);
   }

   /* ------------------------------------------------------------------ */
   /*  Content display: one raw div.line per source line, then the       */
   /*  page.js rendering (markdown-it, mermaid, raw fallback).           */
   /* ------------------------------------------------------------------ */

   function show_file (file) {
      var key = norm (file);
      var src = state.sources[key];
      if (!src) { return; }
      var c = el ('content');
      c.classList.remove ('md');
      c.textContent = '';
      for (var i = 0; i < src.lines.length; i++) {
         var div = document.createElement ('div');
         div.className = 'line';
         div.id = 'ln_' + (i + 1);
         div.textContent = src.lines[i];
         c.appendChild (div);
      }
      state.cur_file = key;
      try { page.render_content (); } catch (e) { console.error (e); }
      try { page.render_mermaid (); } catch (e) { console.error (e); }
   }

   /* A run stop: display the location's file, highlight the line
      debugger style, and make the tree follow the run. */
   function show_location (file, line) {
      var key = norm (file);
      if (state.cur_file !== key && state.sources[key]) {
         show_file (file);
      }
      if (line > 0) {
         page.highlight_line (line, ['hl']);
      }
      select_tree_node (file, line);
   }

   /* A user tree selection: show that file/line the same way, but
      without changing the saved run position (state.pos / state.bc). */
   function show_user_selection (info) {
      var key = norm (info.file);
      if (state.cur_file !== key && state.sources[key]) {
         show_file (info.file);
      }
      if (info.line > 0) {
         page.highlight_line (info.line, ['hl']);
      }
      el ('loc').textContent = 'selected: ' + info.file;
   }

   /* ------------------------------------------------------------------ */
   /*  The scenario tree (jsTree), built from the model message.         */
   /* ------------------------------------------------------------------ */

   function tree_inst () {
      return state.tree_built ? $('#navtree').jstree (true) : null;
   }

   /* The node carrying (file, line): the nearest node at or before
      the line in the file's own index (the scenario's node, or the
      feature node when the line is in a feature's introduction). */
   function find_node (file, line) {
      var entries = state.line_index[norm (file)];
      if (!entries) { return null; }
      var best = null;
      for (var i = 0; i < entries.length; i++) {
         if (entries[i].line <= line) { best = entries[i]; } else { break; }
      }
      return best ? best.id : null;
   }

   function select_tree_node (file, line) {
      var inst = tree_inst ();
      if (!inst) { return; }
      var key = norm (file);
      var doc_id = state.doc_node[key] || null;
      var target_id = find_node (file, line);

      /* Programmatic selects suppress the jstree events: the page's
         click handler is the one that reports user selections. The
         document node is selected whatever the mode: it is always
         visible, so the file name stays highlighted even when the
         tree is folded. select_node's third argument (prevent_open)
         keeps jstree from silently expanding the ancestor chain,
         whatever the Auto expand switch. */
      inst.deselect_all (true);
      var d = doc_id ? inst.get_node (doc_id) : null;
      if (d) { inst.select_node (d, true, true); }
      var n = target_id ? inst.get_node (target_id) : null;
      if (n && (!d || n.id !== d.id)) { inst.select_node (n, true, true); }

      $('#navtree .jstree-alias').removeClass ('jstree-alias');
      if (state.auto_expand) {
         window.bbt_alias_on = false;
         window.bbt_pos_node = null;
         if (n) {
            for (var i = 0; i < n.parents.length; i++) {
               if (n.parents[i] !== '#') {
                  inst.open_node (n.parents[i], false, 0);
               }
            }
            if (n.children.length > 0) {
               inst.open_node (n, false, 0);
            }
            /* Center the node in the tree panel: only #navtree's
               scrollTop is touched, never the page's. */
            var nc = el ('navtree');
            var node_el = el (n.id);
            if (nc && node_el) {
               var nb = nc.getBoundingClientRect ();
               var eb = node_el.getBoundingClientRect ();
               nc.scrollTop += eb.top - nb.top
                  - (nc.clientHeight - node_el.offsetHeight) / 2;
            }
         }
      } else {
         /* Auto expand off: the selected node is typically hidden in
            a folded branch; record the run position and let page.js's
            pos_alias tag the first visible ancestor, so the position
            stays visible without touching jstree's selection state. */
         window.bbt_alias_on = true;
         window.bbt_pos_node = n ? n.id : (d ? d.id : null);
         page.pos_alias ();
      }

      if (d || n) {
         /* WholeRow repaints its visible selection on 'changed'; the
            suppressed selects above emitted none, so emit it here.
            The programmatic guard keeps our own changed handler from
            mistaking it for a user selection. */
         state.programmatic = true;
         try {
            inst.trigger ('changed', {
               action : 'select_node',
               node : (n || d),
               selected : inst.get_selected ()
            });
         } finally {
            state.programmatic = false;
         }
      }
   }

   function build_tree (msg) {
      var docs = msg.documents || [];
      var data = [];
      var seq = 0;

      function new_id () { seq += 1; return 'n' + seq; }

      state.node_info = {};
      state.doc_node = {};
      state.line_index = {};

      function register (file, line, id) {
         var key = norm (file);
         state.node_info[id] = { file : file, line : line };
         var idx = state.line_index[key];
         if (!idx) { idx = state.line_index[key] = {}; }
         idx[line] = id;   // a later registration wins a tie
      }

      docs.forEach (function (doc) {
         var file = decode (doc.name);
         var doc_id = new_id ();
         register (file, doc.line | 0, doc_id);
         state.doc_node[norm (file)] = doc_id;
         var children = [];
         /* The document's direct scenarios (documents with no
            features), then the features and their scenarios. */
         (doc.scenarios || []).forEach (function (s) {
            var sid = new_id ();
            register (file, s.line | 0, sid);
            children.push ({ id : sid, text : decode (s.name) });
         });
         (doc.features || []).forEach (function (f) {
            var fid = new_id ();
            register (file, f.line | 0, fid);
            var fchildren = [];
            (f.scenarios || []).forEach (function (s) {
               var sid = new_id ();
               register (file, s.line | 0, sid);
               fchildren.push ({ id : sid, text : decode (s.name) });
            });
            children.push ({
               id : fid, text : decode (f.name), children : fchildren
            });
         });
         data.push ({ id : doc_id, text : file, children : children });
      });

      /* Finalize the per-file line index as sorted arrays for the
         floor lookup of find_node. */
      Object.keys (state.line_index).forEach (function (key) {
         var m = state.line_index[key];
         state.line_index[key] = Object.keys (m)
            .map (function (k) { return parseInt (k, 10); })
            .sort (function (a, b) { return a - b; })
            .map (function (ln) { return { line : ln, id : m[ln] }; });
      });

      if (state.tree_built) {
         var old = $('#navtree').jstree (true);
         if (old) { old.destroy (); }
         state.tree_built = false;
      }

      $('#navtree').jstree ({
         core : {
            data : data,
            dblclick_toggle : false,
            force_text : true   // node texts as text nodes, not HTML
         },
         plugins : ['wholerow']
      });
      state.tree_built = true;

      /* Re-apply the saved run position on the fresh tree (a model
         message can arrive after the events that set it). */
      if (state.pos.file) {
         select_tree_node (state.pos.file, state.pos.line);
      }
   }

   /* Tree event wiring, bound once: user selections show their
      file/line without moving the saved run position; a click on a
      node's text toggles it open/closed like the arrow does. */
   function wire_tree () {
      $('#navtree').on ('changed.jstree', function (event, data) {
         if (state.programmatic || !state.tree_built) { return; }
         if (!data || data.action !== 'select_node') { return; }
         var info = state.node_info[data.node.id];
         if (!info) { return; }
         show_user_selection (info);
      });
      $('#navtree').on ('click', '.jstree-anchor', function () {
         var inst = tree_inst ();
         if (!inst) { return; }
         var node = inst.get_node (this);
         if (node && node.children.length > 0) {
            inst.toggle_node (node);
         }
      });
   }

   /* ------------------------------------------------------------------ */
   /*  Message handlers                                                  */
   /* ------------------------------------------------------------------ */

   function on_source (msg) {
      var file = decode (msg.file);
      var raw_lines = msg.lines || [];
      var lines = [];
      for (var i = 0; i < raw_lines.length; i++) {
         lines.push (decode (raw_lines[i]));
      }
      var key = norm (file);
      state.sources[key] = { name : file, lines : lines };
      /* The run position may already point at this file while its
         source was not stored yet: display it now, with the
         highlight the position carries. */
      if (state.pos.file && norm (state.pos.file) === key
          && state.cur_file !== key) {
         show_file (file);
         if (state.pos.line > 0) {
            var classes = [];
            if (state.pos.hl)   { classes.push ('hl'); }
            if (state.pos.fail) { classes.push ('fail'); }
            if (classes.length > 0) {
               page.highlight_line (state.pos.line, classes);
            }
         }
         select_tree_node (state.pos.file, state.pos.line);
      }
   }

   function on_model (msg) {
      state.total_steps = msg.total_steps | 0;
      build_tree (msg);
      update_progress ();
   }

   function on_event (msg) {
      var kind = msg.event;
      var file = decode (msg.file || '');
      var label = decode (msg.label || '');
      var feature = decode (msg.feature || '');
      var line = msg.line | 0;
      var failed = !!msg.failed;
      var background = !!msg.background;

      switch (kind) {
      case 'execution_started':
         state.steps_done = 0;
         state.bc = { file : '', feature : '', scen : '' };
         state.pos = { file : '', line : 0, hl : false, fail : false };
         state.run_finished = false;
         set_status ('Execution started');
         break;

      case 'before_file':
         state.bc.file = label;
         state.pos.file = file; state.pos.line = line;
         state.pos.hl = true; state.pos.fail = false;
         set_status ('paused on file');
         show_location (file, line);
         break;

      case 'before_feature':
         state.bc.feature = feature;
         state.pos.file = file; state.pos.line = line;
         state.pos.hl = true; state.pos.fail = false;
         set_status ('paused on feature');
         show_location (file, line);
         break;

      case 'before_scenario':
         state.bc.scen = label;
         state.pos.file = file; state.pos.line = line;
         state.pos.hl = true; state.pos.fail = false;
         set_status ('paused on scenario');
         show_location (file, line);
         break;

      case 'before_step':
         state.pos.file = file; state.pos.line = line;
         state.pos.hl = true; state.pos.fail = false;
         state.bc.file = file;
         if (feature) { state.bc.feature = feature; }
         if (label)   { state.bc.scen = label; }
         set_status ('paused on step');
         show_location (file, line);
         break;

      case 'after_step':
         /* Background steps are re-run for every scenario under
            their scope: they are not counted against the step
            total, exactly like the model's total skips them. */
         if (!background) { state.steps_done += 1; }
         state.pos.file = file; state.pos.line = line;
         state.bc.file = file;
         if (feature) { state.bc.feature = feature; }
         if (label)   { state.bc.scen = label; }
         if (failed) {
            state.pos.hl = false; state.pos.fail = true;
            page.highlight_line (line, ['fail']);
            /* Paused after a failed step only when stop-on-error is
               on and Finish (keep-going) mode is off. */
            if (state.pause_on_error && !state.finished_mode) {
               set_status ('paused after failed step');
               select_tree_node (file, line);
            }
         } else {
            /* Live display of the step that just ran, whatever the
               release mode; the status line keeps the release
               message ("running to ..."). */
            state.pos.hl = true; state.pos.fail = false;
            show_location (file, line);
         }
         break;

      case 'execution_finished':
         /* Marks the run finished but does not close the stream:
            the final summary output still arrives. */
         state.run_finished = true;
         set_status ('Execution finished');
         break;

      default:
         console.warn ('bbt: unknown event kind', kind);
      }

      update_locbar ();
      update_progress ();
   }

   function on_output (msg) {
      var parts = decode (msg.text).split ('\n');
      if (parts.length > 1 && parts[parts.length - 1] === '') {
         parts.pop ();
      }
      for (var i = 0; i < parts.length; i++) {
         term_line (parts[i], false);
      }
   }

   function on_error (msg) {
      var text = decode (msg.message);
      console.error ('bbt: ' + text);
      term_line (text, true);
   }

   function on_state (msg) {
      /* Command-side state, inserted in the same replay history:
         synchronize the controls on late replay. 'finished' is the
         Finish/keep-going mode, not the end of the run. */
      state.pause_on_error = !!msg.pause_on_error;
      state.finished_mode = !!msg.finished;
      update_stop_toggle ();
      if (typeof msg.status === 'string' && msg.status) {
         set_status (decode (msg.status));
      }
   }

   function dispatch (msg) {
      if (!msg || typeof msg !== 'object') { return; }
      switch (msg.kind) {
      case 'source': on_source (msg); break;
      case 'model':  on_model (msg);  break;
      case 'event':  on_event (msg);  break;
      case 'output': on_output (msg); break;
      case 'error':  on_error (msg);  break;
      case 'state':  on_state (msg);  break;
      default:
         console.warn ('bbt: unknown message kind', msg.kind);
      }
   }

   /* ------------------------------------------------------------------ */
   /*  Transport: the SSE event stream and the command POSTs.            */
   /* ------------------------------------------------------------------ */

   function connect () {
      /* Relative to the page URL (/<token>/), so the stream is
         /<token>/events. */
      var source = new EventSource ('events');

      source.addEventListener ('bbt', function (ev) {
         var id = parseInt (ev.lastEventId, 10);
         if (!isNaN (id) && id <= state.last_id) {
            /* Automatic reconnect replay: already processed. */
            return;
         }
         try {
            dispatch (JSON.parse (ev.data));
         } catch (e) {
            console.error ('bbt: bad message', e);
         }
         if (!isNaN (id)) { state.last_id = id; }
      });

      source.onerror = function () {
         if (source.readyState === EventSource.CLOSED) {
            set_status (state.run_finished
               ? 'session closed' : 'connection lost');
         }
         /* Otherwise EventSource is reconnecting on its own; the
            replayed history is de-duplicated by the id check above. */
      };
   }

   function post_command (path) {
      fetch (path, { method : 'POST' }).then (function (resp) {
         if (!resp.ok) {
            term_line ('command ' + path + ' failed: HTTP '
                       + resp.status, true);
         }
      }).catch (function (err) {
         term_line ('command ' + path + ' failed: ' + err, true);
      });
   }

   /* ------------------------------------------------------------------ */
   /*  Initialization                                                    */
   /* ------------------------------------------------------------------ */

   function init () {
      update_stop_toggle ();
      update_auto_expand_toggle ();
      update_progress ();
      update_locbar ();
      set_status ('starting');

      el ('step').addEventListener ('click', function () {
         post_command ('command/step');
         set_status ('running to next stop');
      });
      el ('to_scenario').addEventListener ('click', function () {
         post_command ('command/scenario');
         set_status ('running to next scenario');
      });
      el ('to_feature').addEventListener ('click', function () {
         post_command ('command/feature');
         set_status ('running to next feature');
      });
      el ('to_file').addEventListener ('click', function () {
         post_command ('command/file');
         set_status ('running to next file');
      });
      el ('finish').addEventListener ('click', function () {
         post_command ('command/finish');
         state.finished_mode = true;
         set_status ('running to the end, no more stops');
      });
      el ('stop_toggle').addEventListener ('click', function () {
         state.pause_on_error = !state.pause_on_error;
         post_command (state.pause_on_error
            ? 'command/pause/on' : 'command/pause/off');
         update_stop_toggle ();
      });
      el ('auto_expand').addEventListener ('click', function () {
         state.auto_expand = !state.auto_expand;
         update_auto_expand_toggle ();
         /* Apply it right away to the current location, so that the
            tree follows without waiting for the next stop. */
         if (state.pos.file) {
            select_tree_node (state.pos.file, state.pos.line);
         }
      });

      wire_tree ();
      connect ();
   }

   init ();
})();
