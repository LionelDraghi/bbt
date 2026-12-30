# Optional interactive debugger <!-- omit from toc -->

Source: owner request and architecture arbitration, 2026-12-29.

Status: implementing. The owner selected an out-of-process debugger with a
control protocol, preserving `--gui --backend=<kind>` without adding Gnoga
to the backends. The browser remains the reference client at equivalent
functionality; a reduced TUI is a possible later client. The wire schema and
endpoint/token passing were fixed on 2026-12-29 as recorded below. The
source-crate asset installation was selected and validated on 2026-12-29;
a no-toolchain binary crate remains a separate possible delivery.

## Contents <!-- omit from toc -->

- [Need](#need)
- [Intended outcome](#intended-outcome)
- [Scope](#scope)
- [Non-goals](#non-goals)
- [Acceptance criteria](#acceptance-criteria)
- [Specification](#specification)
  - [Process and dependency model](#process-and-dependency-model)
  - [Control protocol](#control-protocol)
  - [Browser client](#browser-client)
  - [Packaging and build](#packaging-and-build)
  - [Implementation increments](#implementation-increments)
- [Executable scenarios](#executable-scenarios)
  - [Background](#background)
  - [Scenario: a normal run needs no debugger](#scenario-a-normal-run-needs-no-debugger)
  - [Scenario: a missing debugger executable gives an install hint](#scenario-a-missing-debugger-executable-gives-an-install-hint)
  - [Scenario: explain needs no debugger](#scenario-explain-needs-no-debugger)
- [Verification beyond bbt](#verification-beyond-bbt)
- [Design implications](#design-implications)
- [Packaging decision](#packaging-decision)
- [Finalization target](#finalization-target)

## Need

The root `bbt` crate currently declares Gnoga, and `bbt_lib.gpr` compiles
`src/bbt-gui.adb` into the static library linked by the core and every
backend executable. The solved dependency chain is:

```text
bbt -> gnoga -> simple_components -> libgnutls + unixodbc
gnoga -> uxstrings -> simple_components
```

On 2026-12-29, `gprls -P bbt.gpr --closure` reported 56 Gnoga files,
58 Simple Components files and 10 UXStrings files: 58 Ada bodies and about
1.62 MiB of source, in addition to the 55 bodies and 798 KiB of the bbt
sources themselves. `make build` also runs `tools/prepare_gnoga.sh` to trim
and patch the cached dependency.

This weight is paid by users who only run command-line scenarios. It is
already recorded as a build-time concern in
[concerns.md](../dev/concerns.md) and as a motivation for
[bin_crate.md](bin_crate.md).

D16 deliberately kept the debugger embedded so that `--gui` works in every
backend variant. The new requirement is to remove that weight from the core
and the backends **without losing this combination**.

## Intended outcome

- Building or installing the core `bbt` crate resolves and compiles no
  debugger or web-toolkit dependency.
- A normal run starts no debugger process and opens no control listener.
- `bbt --gui` uses an optional `bbt_dbg` executable found in `PATH`; when it
  is absent, the user gets an actionable installation error before document
  analysis.
- `bbt --gui --backend=<kind>` keeps working, with the backend registered in
  the engine process and no Gnoga dependency added to that backend.
- The browser debugger preserves the current interactive execution
  semantics and user-visible functionality.
- The protocol also allows a later, reduced TUI client without changing the
  execution engine.

## Scope

- A versioned control protocol between an engine process and a debugger
  process.
- A remote controller adapter in the core, implementing the existing
  `BBT.Execution_Control.Controller` interface.
- The `bbt --gui` delegation to an optional `bbt_dbg` process, including
  argument forwarding, exit-status propagation and missing/version-mismatched
  debugger diagnostics.
- A `bbt_dbg` crate containing the debugger client and its assets.
- The port of the debugger client from direct access to private engine
  packages to the public control protocol.
- A minimal loopback HTTP frontend using Server-Sent Events (SSE) for events
  and POST for commands, replacing Gnoga in `bbt_dbg`.
- Automated protocol/integration tests, dependency guards, build measurements
  and the documentation updates listed under Design implications.

## Non-goals

- No change to scenario execution semantics, halt points, scopes, results or
  exit-status rules.
- No new debugger commands such as breakpoints, explicit Pause, Restart or
  Run_To in this change.
- No redesign of the GUI-testing backends or of their vocabulary.
- No dynamic plugin loading.
- No TUI in the first delivery; it may be proposed separately as another
  client of the same protocol.
- No remote debugging over non-loopback interfaces.
- No new external web or GUI toolkit in the final debugger frontend.
- No requirement that third-party clients be supported in the first delivery.

## Acceptance criteria

- The root solved solution and the `bbt.gpr` source closure contain neither
  `gnoga`, `simple_components`, `uxstrings`, `libgnutls` nor `unixodbc`.
  Backend solutions contain no Gnoga either.
- The root build no longer invokes `prepare_gnoga.sh`; unused Gnoga patches
  are removed.
- A clean core build and a release binary are measured against a recorded
  pre-change baseline on the same machine and profile. The measurements are
  reported; any regression is explained rather than hidden by a different
  build environment.
- A normal CLI run works with no `bbt_dbg` in `PATH`, starts no debugger
  process and opens no control listener.
- `--gui` without `bbt_dbg` fails with the installation hint pinned below,
  before document analysis and before any scenario runs.
- `explain` remains available without `bbt_dbg`.
- A protocol-version, token or framing mismatch fails explicitly before
  document analysis; there is no silent fallback to an embedded debugger.
- The engine/backend combination passes an integration test for
  `--gui --backend=<kind>` on every implemented backend and supported
  platform.
- The browser checklist in this proposal passes on Linux, macOS and Windows,
  including late-page replay, tab close and final exit status.
- Loopback-only binding, session-token checks and browser Origin/Host checks
  have automated negative tests.
- `make check` is green, and the protocol has automated tests independent of
  the manual `make GUI=1` harness.
- The core `bbt_bin` archive remains self-contained. The debugger package
  installs or embeds all its assets and passes an equivalent clean-prefix
  smoke test.

## Specification

### Process and dependency model

The dependency direction is one way:

```text
bbt_dbg -> public control-protocol units in bbt
bbt      -/-> bbt_dbg at build time; runtime PATH lookup only
```

No additional protocol crate is introduced in the first delivery. The wire
protocol is owned by public units of the core crate, so both first-party
processes share its definitions and its version. `BBT.Execution_Control`,
`BBT.IO` and the model packages remain private implementation details of the
engine; `bbt_dbg` does not with them.

The process chain is:

```text
bbt --gui [--backend=<kind>] ...
  -> starts bbt_dbg and waits for its exit status
     -> bbt_dbg starts the browser frontend
     -> bbt_dbg starts the engine with --gui removed and a hidden
        control-endpoint option
        -> without --backend: bbt runs the engine
        -> with --backend: the existing launcher replaces the process by
           bbt_<kind>, which registers its backend before the control run
```

The original launcher appends a hidden `--engine=<path>` argument for
`bbt_dbg`, carrying its own executable path so that a backend variant launches
the same variant again. `bbt_dbg` removes `--engine=...` and `--gui`, then
appends `--control=<port>` before launching the engine. All other arguments,
including `--backend=<kind>`, are forwarded unchanged. The GUI delegation is
performed before the backend delegation and only for the `Run` and `None`
commands, so `explain --gui` never requires a debugger.

The engine token is passed in the child-specific environment variable
`BBT_CONTROL_TOKEN`, not in the command line. The browser uses a different
random token in its loopback URL path.

The control endpoint is dedicated and is not multiplexed on standard input,
standard output or standard error. The engine's standard streams are
inherited or forwarded unchanged: reports remain ordinary bbt output and are
not parsed out of a protocol stream. Exit status is propagated from the
engine to `bbt_dbg`, then to the original `bbt` process.

A normal run without `--gui` has no remote controller, no debugger child and
no listening control socket.

### Control protocol

The existing `BBT.Execution_Control` remains the authoritative execution
state machine. A remote controller adapter in the engine implements its
existing `Controller` interface and translates events and commands to the
wire protocol. The debugger does not acquire a second execution engine.

The channel has these properties:

- loopback only, with an endpoint chosen by `bbt_dbg` and distinct from the
  browser HTTP endpoint;
- a handshake carrying the protocol version and a random session token;
- explicit rejection of incompatible versions, invalid tokens and malformed
  frames before document analysis;
- length-prefixed frames and fields, so source text, output bytes, newlines
  and Windows paths do not depend on delimiter escaping;
- explicit close semantics: loss of the debugger channel releases a halted
  engine with `Finish`, matching the current tab-close behavior; loss of the
  engine closes the debugger session and propagates the engine status.

The initial message semantics are:

| Direction | Messages |
|---|---|
| Engine to debugger | handshake, source registration and content, analyzed model tree and step total, `Execution_Started`, `Before_File`, `Before_Feature`, `Before_Scenario`, `Before_Step`, `After_Step`, output line, `Execution_Finished`, fatal error |
| Debugger to engine | handshake, `Continue(Next_Step/Next_Scenario/Next_Feature/Next_File)`, `Finish`, `Set_Pause_On_Error`, close |

Events carry the same location, failure, label, feature and background-step
information as the current in-process events. Source registration carries
the verbatim content read at analysis time; the debugger client does not
read scenario files itself.

The implementation fixed protocol version 1 and the following wire format on
2026-12-29:

- every frame starts with a 16-byte header: four magic bytes `BBTC`, an
  unsigned 16-bit version, an unsigned 16-bit message kind and an unsigned
  64-bit payload length, all integers in big-endian order;
- the maximum payload and field length is 64 MiB; readers reject longer
  frames before allocating their payload;
- payload integers are unsigned and big-endian; booleans are one byte, 0 or
  1; variable-length fields are an unsigned 64-bit length followed by their
  raw bytes;
- session tokens are 32 bytes of operating-system entropy, encoded as 64
  hexadecimal characters. POSIX reads `/dev/urandom`; Windows uses
  `BCryptGenRandom` with `BCRYPT_USE_SYSTEM_PREFERRED_RNG`.

| Message | Kind | Payload |
|---|---:|---|
| Handshake | 1 | one field containing the 64-character token |
| Handshake_Ack | 2 | empty |
| Source | 3 | file-name field, unsigned 64-bit line count, then one field per line |
| Event | 4 | unsigned 16-bit event kind, file-name field, unsigned 64-bit line and column, one-byte failed flag, label field, feature field, one-byte background flag |
| Output | 5 | one raw-byte field |
| Continue | 6 | unsigned 16-bit scope |
| Finish | 7 | empty |
| Set_Pause_On_Error | 8 | one boolean byte |
| Close | 9 | empty |
| Error | 10 | one message field |
| Model | 11 | unsigned 64-bit total step count and unsigned 64-bit document count, then each visible document |

A Model document contains its name field and line, its direct visible
scenarios, then its visible features. A scenario contains its name field and
line; a feature contains its name field and line followed by its visible
scenarios. Counts are unsigned 64-bit values and precede each nested list.
The sender applies the same filtered/background exclusions as the current
`Build_Tree`. The engine sends Model after document analysis and before the
first execution event, so a late browser can rebuild the complete tree and
progress total without reading the model or the scenario files.

The engine connects to the debugger listener and sends Handshake first.
The debugger validates version and token, then answers Handshake_Ack. Only
one engine connection is accepted per debug session.

### Browser client

The browser remains the reference client at equivalent functionality. The
final frontend adds no external web toolkit: its HTTP transport uses
`GNAT.Sockets`, and its engine client uses the public protocol units:

- static assets are served on loopback;
- SSE streams events from `bbt_dbg` to the browser;
- POST sends commands from the browser to `bbt_dbg`;
- WebSocket is not required for the first delivery;
- the existing browser port scan from 8080 to 8099 and the session URL on
  standard error are preserved;
- `bbt_dbg` opens the default browser; if automatic opening fails, it prints
  a warning and leaves the printed URL usable.

The HTTP listener binds only to loopback. The session URL carries a random
token, and command/event endpoints validate the token and browser
Origin/Host headers to reject cross-site and DNS-rebinding attempts.

The following current behavior is preserved:

- Next step, Next scenario, Next feature, Next file and Continue;
- Stop-on-error toggle and scoped-continue semantics;
- file/feature/scenario breadcrumb, status line and progress count;
- scenario tree, navigation and auto-expand behavior;
- Markdown rendering, current-step and failure highlighting;
- terminal output mirroring;
- one live page at a time, with the last connected tab taking over;
- full state replay to a late or reloaded tab;
- tab close releasing a halted run in keep-going mode;
- final result summary and exit status after the session closes.

The vendored Markdown, Mermaid and jsTree assets are reused where their
licenses permit. The Gnoga-specific boot and message glue is replaced.

### Packaging and build

The root manifest loses its Gnoga dependency. The debugger has its own
manifest, executable and assets; the core locates it only at run time.

During the process-split increment, Gnoga may temporarily remain inside the
optional `bbt_dbg` crate to isolate the architectural change. It is removed
from that crate by the SSE frontend increment. It is never reintroduced into
the core or backend manifests.

The core `bbt_bin` archive keeps its current self-contained contract. The
optional debugger is a source crate whose GPR `Install` package declares
`html`, `js` and `css` as artifacts under `share/bbt_dbg`. Installation thus
produces `<prefix>/bin/bbt_dbg` and `<prefix>/share/bbt_dbg/`; the server
looks next to the executable for development, then in `../share/bbt_dbg`
for an installed layout, without requiring Alire environment variables.
Missing assets are reported at startup. Standalone builds use the generated
`bbt_dbg_config.gpr`; local builds use the wrapper in `dev_config/`.
A `bbt_dbg_bin` crate for users without GNAT remains a separate option, not
a prerequisite of this delivery.

### Implementation increments

1. Add characterization tests for the current control API and a minimal
   protocol spike, including framing, handshake and disconnect tests.
2. Add the remote controller adapter and port the debugger client to the
   public protocol, initially still using Gnoga inside the optional client.
3. Introduce the `bbt_dbg` process and launcher delegation; verify backend
   composition and add the core/backend dependency guards.
4. Replace Gnoga inside `bbt_dbg` with the SSE + POST frontend, remove the
   root build preparation and measure clean builds and release binaries.
5. Update packaging and durable documentation. A reduced TUI is a separate
   later proposal using the same protocol.

## Executable scenarios

These scenarios use an isolated `PATH` containing no `bbt_dbg`. The nested
scenario invokes `./bbt` explicitly, so it does not need `PATH` either.

### Background

- Given the new dir `empty-path`
- Given the environment variable `PATH` is `empty-path`
- Given the file `scen.md` containing
~~~
## Scenario: nested version

- When I run `./bbt --version`
- Then the output contains `bbt version`
~~~

### Scenario: a normal run needs no debugger

- When I run `./bbt scen.md`
- Then the output contains `1 scenarios OK`
- And the exit code is `0`

### Scenario: a missing debugger executable gives an install hint

The error follows the existing backend-selection diagnostic style and names
both the missing program and the command that installs it.

- When I run `./bbt scen.md --gui`
- Then the output is `Error: bbt_dbg executable not found in PATH; install it with: alr install bbt_dbg`
- And the exit code is `1`

### Scenario: explain needs no debugger

Analysis and reconstruction are not execution, so they remain available on a
machine without the optional debugger.

- When I run `./bbt explain scen.md --gui`
- Then the output contains `nested version`
- And the exit code is `0`

The real browser session, protocol mismatch, backend combination and security
checks require controlled debugger/engine peers and belong to the integration
tests below rather than to these CLI scenarios.

## Verification beyond bbt

- Unit tests: frame fragmentation and coalescing, malformed lengths, unknown
  message kinds, version and token mismatches, command/event encoding,
  arbitrary-byte payloads and close behavior.
- Integration tests: a fake engine and a fake debugger exchange the complete
  event/command sequences; a real engine runs with a scripted controller;
  backend registration, argument forwarding and exit-status propagation are
  checked end to end.
- Security tests: non-loopback binding is refused, invalid tokens and
  Origin/Host headers are rejected, and a disconnected debugger releases the
  engine without leaving an orphan process.
- Dependency guards: `alr show --solve` and `gprls -P bbt.gpr --closure` are
  checked in CI for the forbidden debugger stack, with equivalent guards for
  backend solutions.
- Performance: record clean-build wall time and release binary size before
  and after the split on the same machine and profile; record the debugger
  frontend dependency closure separately.
- Browser verification: replay the current `make GUI=1` manual harness and
  the functionality checklist on Linux, macOS and Windows.
- Packaging: run the core `make bin-check` and the equivalent clean-prefix
  smoke test for the optional debugger package.
- SPARK / proof: not applicable to this architectural change; no new proof
  obligation is introduced.

## Design implications

- Proposes to supersede the [D16](../dev/design_discussions.md#d16-one-repository-several-crates-the-gui-backends)
  decisions that the interactive debugger stays embedded in `bbt_lib` and
  that a separate debugger with a protocol is rejected. The rest of D16,
  including separate GUI-testing backend crates, remains.
- Proposes to amend [bin_crate.md](bin_crate.md): its "no second executable
  name, no wrapper script, no debugger split" non-goal would no longer apply
  to the optional debugger. The core binary crate remains a single
  self-contained `bbt` executable.
- Extends [interactive_execution.md](interactive_execution.md): the debugger
  remains a client of the execution-control API, but that client is now
  remote. The API semantics do not change.
- Updates [backends.md](../backends.md), the launcher documentation, the
  crate/publication list and the release procedure for `bbt_dbg`.
- Updates or closes the build-weight entry in
  [concerns.md](../dev/concerns.md) when the measured result is available.
- Requires a licensing review of the final core and debugger dependency
  closures during Finalize.

## Implementation log

2026-12-29, during implementation:

- The version 1 frame and message codecs pass 33 focused checks, including
  fragmented frames, arbitrary bytes, nested models and malformed input.
  The execution-control characterization and the scripted remote-controller
  tests pass, including a real blocking `Continue` and disconnect release.
- The three CLI scenarios in this proposal pass: normal run without a
  debugger, actionable missing-`bbt_dbg` diagnostic, and `explain --gui`
  without delegation.
- The root Alire update removed `gnoga`, `simple_components`, `uxstrings`,
  `libgnutls` and `unixodbc`. `make build` and `make debugger` pass, and
  `gprls --closure` on both projects contains none of those dependencies.
- On the same Linux validation profile, the core executable decreased from
  20,470,528 to 12,631,800 bytes. The core static archive is now 10,998,020
  bytes (9,899,848 before this change), reflecting the added protocol and
  remote adapter; the optional debugger executable is 6,883,048 bytes.
  A clean-build wall-time comparison has not been run yet.
- The SSE frontend serves the static page and large vendored bundles from
  bounded 8 KiB buffers. Chromium headless rendered the Markdown source and
  current-step highlight without server errors; closing the tab released
  the run. Direct HTTP checks confirmed 403 responses for bad Host, Origin
  and token, full history replay, and a 204 response to `finish` followed by
  the engine summary and exit status.
- `make -C bbt_dbg check` discovers and passes 16 automated integration
  tests with scripted engines: assets and large bundles, bad
  Host/Origin/token/traversal, SSE replay and takeover, explicit `finish`,
  tab-close release, exit-status propagation, an idle HTTP connection and
  the installed asset layout.
- A real `alr install --prefix=<temporary>` with a temporary local `bbt` pin
  installed `bin/bbt_dbg` and all three asset trees under
  `share/bbt_dbg`. The pin was removed afterwards. Launched outside the
  Alire environment, the installed binary served the index, `app.js`, the
  2,777,841-byte Mermaid bundle and the jsTree CSS in full, accepted
  `finish` with HTTP 204 and propagated exit status 0. Both local and
  standalone Alire builds pass with the portable project-configuration
  setup.
- The root validation pass after Gnoga removal is green: `make build`,
  `make debugger`, the unit suites and `make check`, with 299 functional
  scenarios, 10 examples, 5 non-regression scenarios and all
  protocol/remote tests OK.
- Final-review corrections are covered by focused tests: halt preparation
  now precedes notification and uses a release generation, so a Continue
  sent during `Handle` is not lost; `Clear_Controller` restores
  non-interactive execution; handshakes and HTTP headers have timeouts;
  SSE reconnects announce a 500 ms retry and old SSE tasks are reaped;
  repeated listeners use `SO_REUSEADDR`; Markdown raw HTML is disabled,
  Mermaid uses strict mode and new tabs are opener-isolated. Unit-test
  failures are no longer masked by Make, and CI builds the debugger on all
  three runners and runs its POSIX frontend harness on Linux.

The final root validation rerun is also green with the same 299 + 10 + 5
scenarios and all unit suites. Still open before Finalize: remaining
lower-severity review hardening (debugger-session socket writes under its
protected lock and unbounded replay history), clean-build timing, the
supported-platform browser/backend matrix, and the remaining interactive
browser checklist.

## Packaging decision

Resolved on 2026-12-29: publish the source crate with `gprinstall` assets
under `share/bbt_dbg`, with no embedding and no additional runtime
dependency. The exact `bbt` dependency keeps the engine and debugger wire
versions in lockstep. A `bbt_dbg_bin` crate may be proposed separately for
users who need installation without GNAT.

## Finalization target

Finalize [interactive_execution.md](interactive_execution.md) into the durable
CLI debugger documentation, incorporating this proposal, and move the
applicable scenarios to the nearest CLI feature page (following
[A320_Backend_Selection.md](../cli_features/A320_Backend_Selection.md)).
Record the final architecture and rejected alternatives in D16. Update
[backends.md](../backends.md), [bin_crate.md](bin_crate.md), the release
procedure, the README installation instructions and the TDL entry. Remove
this proposal only after those durable destinations contain its useful
content.
