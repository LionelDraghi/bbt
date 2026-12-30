<!-- omit from toc -->
Project Status 
==============

- [Development Status](#development-status)
- [Help, comments, suggestions, feedback...](#help-comments-suggestions-feedback)
- [TDL](#tdl)
  - [High priority](#high-priority)
  - [Low priority](#low-priority)

## Development Status

- [Changelog](../changelog.md)

## Help, comments, suggestions, feedback...

- [Discussions](https://github.com/LionelDraghi/bbt/discussions)
- [Issues](https://github.com/LionelDraghi/bbt/issues)

## TDL

Note that Ideas are welcomed. You may submit yours through [Issue](https://github.com/LionelDraghi/bbt/issues), or by directly pushing a new file in docs/proposed.

### High priority

- Explicit terminal context  
  The interactive scenarios (`type` / `enter`) now always run on a
  pseudo terminal: the "answers fed through a pipe" context
  (`printf 'y\n' | ask`) is not testable anymore, although it is a
  real deployment context, that a program detecting a non-terminal
  standard input behaves differently there. An explicit context
  keyword, e.g. `When I run in a terminal`, pipes staying the
  default, would let a scenario state the deployment context it
  tests, instead of the harness inferring it from the steps.  
  cf. [pty](../proposed/pty.md)

- ada-util upstream proposals  
  Three functions that would simplify the bbt engine and add value
  to the library: `Wait_Event` (the missing event model, that would
  also make the Windows pump port trivial), `Set_Terminal_Size`,
  and a non blocking termination check. Filed on stcarrez/ada-util
  as #72, #73 and #74; the PRs #75 and #76 were taken into account
  upstream and closed. What remains is the release of the next
  utilada version and its publication in Alire, so that bbt can
  raise its `utilada` constraint and use the functions.  
  cf. [pty](../proposed/pty.md)

- optional interactive debugger
  Move the interactive debugger out of the core crate and into an optional
  `bbt_dbg` process, controlled through a versioned loopback protocol so
  `--gui --backend=<kind>` keeps working without linking Gnoga into the
  backends. Replace Gnoga in the debugger with a minimal GNAT.Sockets
  HTTP/SSE frontend; a reduced TUI may become a later client of the same
  protocol.
  cf. [optional debugger](../proposed/optional_debugger.md)

### Low priority

- AppImage tooling trial  
  Trial the AppImage produced by the new `alr2appimage-action` setup
  (install and run the image from a test release) before switching
  the release workflow to it.

- model types encapsulation: limited private  
  The model specs (`bbt-model-documents.ads`, `bbt-model-features.ads`,
  `bbt-model-scenarios.ads`, `bbt-model-steps.ads`) still expose more
  than needed (`Document_Type` is not private yet, cf. the fixme in the
  spec). A first pass at making the model types limited private was
  stashed away unfinished (git stash « passage en limited private du
  modèle », April 2026, ~100 lines on the model specs only): it is kept
  as the historical basis, but is two major refactors old — the work is
  to be redone on the current code base, using the stashed intent as a
  guide, and completed (cf. also the `Fixme: should be private` marks
  in the model specs).

- a User Guide entry on snapshot testing / golden files  
  [UG.md](../UG.md) has no section on comparing a whole output against a
  reference file: when it is the right technique, how to keep the
  reference stable (time tags, paths, version numbers, ... masked with
  the `(ignoring ...)` clause), how to generate and refresh the
  reference file, and when to prefer focused `is` / `contains` /
  `matches` checks instead. cf. [A080_Then_Output_Equal_To_File.md](../cli_features/A080_Then_Output_Equal_To_File.md),
  [A300_Ignoring.md](../cli_features/A300_Ignoring.md) and the bbt skill
  authoring principles on expected results.

- the (ignoring ...) clause on the matches steps  
  The clause is currently accepted on the comparison steps `is`,
  `contains` and their negated forms, on output, file and error output,
  but rejected on `matches` / `does not match`. The semantics, when
  allowed, is arbitrated: the clause masks the volatile parts **of the
  actual line, outside of what the regexp already matches** — the
  regexp itself is applied as is, never masked. In other words, each
  part of the line must be either matched by the regexp or masked by
  the clause: the regexp states the stable part it checks precisely,
  and the clause neutralizes the rest (a varying counter, a time tag,
  a path ...), instead of forcing the regexp to abstract the volatile
  parts itself.  
  The change is twofold: the classification in Validate_Step_State
  (bbt-scenarios-steps-validate_step_state.adb), and the check itself,
  which must combine the regexp spans and the clause masks on the line
  before deciding (the other comparisons mask both sides before
  comparing, which does not transpose to a regexp).  
  Scenarios to be added in [A300_Ignoring.md](../cli_features/A300_Ignoring.md).

- masking patterns scope and danger: review whether the doc, help and
  examples warn enough about the `(ign ...)` clauses dangers - silently
  weakened checks, too broad patterns, interactions between named
  patterns (e.g. a clock time vs a location). The `version` pattern is
  too permissive: it masks any isolated decimal, not only version
  numbers, so durations in compared files are silently filtered too.
  To be treated later.
- cleanup level 2, snapshot and diff of the exec dir: implemented as
  `--cleanup=full` (cf. [B010](../cli_features/B010_Deleting_created_files.md)
  and the changelog); to be validated on Windows and macOS  

- non interactive commands output redirect  
  Let the child write the output files directly through the
  library redirections, instead of pumping, for the commands that
  run to completion; the pump would remain for the interactive
  commands only.  
  cf. [non_interactive_redirect](../proposed/non_interactive_redirect.md)

- run in shell step: implemented (cf.
  [A310_Run_Shell.md](../cli_features/A310_Run_Shell.md) and the design
  discussion [D11](design_discussions.md))  
  A dedicated step running the command through a configurable
  shell (`--shell` setting, `BBT_SHELL` override), for the steps
  that need pipes, redirections or command substitutions; before it,
  the author had to spawn the shell explicitly, e.g.
  `sh -c "cmd1 | cmd2"`.

- append / remove  
  To append / remove text to an existing text file

- implement a "case insensitive" modifier
- explore the possibility to run multiple exe in //, while staying simple.  
  Maybe by using the AdaCore spawn lib.

- "no new files" and "no env change" check


- status bar animation during long commands  
  The status bar, displayed by default on a terminal, draws a
  transient bar on the current line, with a spinner and a
  `<done>/<total>` scenario counter
  (cf. [B210_Status_Bar.md](../cli_features/B210_Status_Bar.md)).
  The spinner advances at each step only: it stays frozen while a
  single command runs for a long time. A background task refreshing
  the bar on a timer would remove this, at the cost of serializing
  the writes on the standard output.  
  cf. the [status bar rendering](design_discussions.md) design discussion

- readers and writers organization  
  Factorize the format knowledge (Markdown_Utilities is a first
  step), and design for a future non Markdown format: Text_Writer
  is de facto a second Markdown writer, and the balance between
  factorization and flexibility has to be worked.  
  cf. the [readers and writers organization](design_discussions.md)
  design discussion

- ignoring volatile parts in comparisons  
  Time tags, machine dependent absolute paths and Windows versus Unix
  path syntax frequently break comparisons on parts the scenario does
  not target; the workarounds (full line regexps in `matches`, sed
  filtering) are heavy and weaken the stable part of the check. An
  explicit `ignoring` clause on the comparison steps masks or
  normalizes the volatile parts on both sides before comparing.  
  The keyword is arbitrated and the step clause increments (`ignoring time`,
  `ignoring dir`, `ignoring version`, `ignoring location`,
  `ignoring path syntax`, and any regexp as in
  `ignoring [0-9.]+`) are specified and implemented
  in [A300_Ignoring.md](../cli_features/A300_Ignoring.md); the `Given`
  step, the command line option
  and the scope precedence are deferred, as is the diff display
  showing the ignored segments in a distinct color, which pairs with
  the [diff display alignment](design_discussions.md).  
  cf. the [ignoring design discussion](design_discussions.md)

- Table input (In gherkin : `Scenario Outlines` / `Examples` https://cucumber.io/docs/gherkin/reference/)
May imply to switch to Max Reznik's more sophisticated MarkDown parser...

- Adding a command line completion generation  
  cf. to https://rust-lang.github.io/rustup/installation/index.html#enable-tab-completion-for-bash-fish-zsh-or-powershell  
  and https://github.com/carapace-sh



### GUI backends

The structure and the design decisions are [D16](design_discussions.md)
and [backends.md](../backends.md); what follows is the development work
they left open.

- webapp backend  
  Migrate the webdriver prototype into `backends/webapp` (crate
  `bbt_webapp`), with its witness `Apps/ToDoMVC/web` — one gnoga-served
  application, and the static WAI-ARIA page served as data —, its own
  CI, and its rows in the [capability matrix](../gui_matrix.md). Then add
  it to `IMPLEMENTED` and to the parameter lines of `backends/Makefile`.

- Adi2 backend  
  Done: `backends/adi2` (crate `bbt_adi2`) and its witness
  `Apps/ToDoMVC/adi2`, both ran the shared suite green locally, and
  their cross-table rows are in [backends.md](../backends.md). What is
  left: the witness pins
  [ovenpasta/adi2](https://github.com/ovenpasta/adi2) at a commit,
  because the crate is not in the community index — publish it there,
  or keep the git-URL pin and say so in the witness README; and give
  the backend its CI job, which no workflow has yet (the shared suite
  needs a display and a development-profile Adi2 build).

- absorb the remaining GUI vocabulary  
  Ten proposals are still in `docs/proposed` (G025, G030, G040, G045,
  G050, G055, G060, G065, G070, G090). Each enters the single
  grammar (`src/bbt-scenarios-steps-initialize_gui_grammar.adb`), its
  scenarios in `Apps/ToDoMVC/ToDoMVC.md`, its entries in
  `docs/gui_features.md`, `docs/specifications.md` and the
  [capability matrix](../gui_matrix.md),
  then its proposal file disappears. Two of them entered partially: the
  `is selected` state of G045 and the `listbox` / `option` role pair of
  G050, absorbed by G015 and G080, the rest of both proposals pending.

- publish the backend crates  
  `alr publish --skip-submit` for `bbt_backends` and `bbt_gtk4`, then
  the index submissions; align their versions on the core crate (`0.6.1`
  against `0.7.0-dev` today), and add the step to the release procedure.

- the backend CI fills the capability matrix  
  `backend-gtk4.yml` runs the shared suite but records no per-platform
  status: the [matrix](../gui_matrix.md) is still maintained by hand,
  its `?` cells waiting for a recorded run.

- retire the prototypes repository  
  Merge what remains useful of its documents into `docs/`, then archive
  it read-only. What the migration kept, when the backends were
  extracted: the prototype scenario parser is dropped (one core
  grammar), the AT-SPI backend prototype became `backends/gtk4`, the
  webdriver one becomes `backends/webapp`, the Adi2 one
  `backends/adi2`; the witness gnoga applications become
  `Apps/ToDoMVC/web` (one dynamic target, one static ARIA page); the
  prototype test scenarios merged into the core grammar and
  `Apps/ToDoMVC/ToDoMVC.md`; the manifesto, comparables and roadmap
  documents merged selectively into `docs/`; the Adi2 library was
  extracted as its own crate.

- core manifest guard  
  A CI check that `libglib` and `libatspi` appear nowhere in the root
  manifest nor in its solved solution.

- backend documentation  
  The README installation section per backend kind, a User Guide
  section on running GUI scenarios, the `AGENTS.md` build pointers
  (`make gtk4`, `make check BACKEND=gtk4`, `make -C backends`), and the
  `--backend` line in the base help (`docs/help/base.txt`).
- README illustrations
  Two screenshots for the README "Why bbt" section: one showing
  `bbt explain` / a failure with its precise diagnostics in operation,
  one showing a GUI test scenario driving an app. Deferred when the
  README was rewritten short (they would lengthen the page and are
  better produced once the GUI backends settle).
