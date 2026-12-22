# bbt — the test tool that runs your documentation

[![Alire](https://img.shields.io/endpoint?url=https://alire.ada.dev/badges/bbt.json)](https://alire.ada.dev/crates/bbt.html)
[![License](https://img.shields.io/badge/License-Apache_2.0-blue.svg?style=flat-square)](https://opensource.org/licenses/Apache-2.0)
[![Awarded](https://img.shields.io/badge/Ada_Crate_of_the_Year-2024-blue?style=flat-square)](https://blog.adacore.com/ada-spark-crate-of-the-year-2024-winners-announced)
[![CI](docs/tests_results/CI/badge.svg)](https://github.com/LionelDraghi/bbt/actions/workflows/build-test.yml)

*bbt* — *Black Box Tester* — checks that a program does what its
documentation says, by running that documentation.

Write scenarios in plain Markdown, in almost plain English:

```markdown
### Scenario: The `--version` option displays both the version and the copyright

- When I run `gcc --version`
- Then the output matches `gcc .*[0-9]+\.[0-9]+\.[0-9]+`
- And  the output contains `Copyright (C) 2026 Free Software Foundation, Inc.`
```

then run the document:

```text
$ bbt demo.md

# Document: demo.md
   ### Scenario: The `--version` option displays both the version and the copyright
    - OK : When I run `gcc --version`
    - OK : Then the output matches `gcc .*[0-9]+\.[0-9]+\.[0-9]+`
    - OK : And  the output contains `Copyright (C) 2026 Free Software Foundation, Inc.`
    - [X] scenario "The `--version` option displays both the version and the copyright" pass

## Summary : **Success**, 1 scenarios OK
```

No test script, no separate test file: your README, user guide or spec
*is* the test. When the code and the documentation drift apart, *bbt*
notices.

**Status** — *bbt* is mature for CLI testing (Linux, macOS, Windows).
The scenario format is being extended to GUI apps — windows, buttons,
text fields, driven through dedicated backends — but that part is
still experimental and unpublished (see
[GUI features](docs/gui_features.md)).

## Why bbt?

- **Your documentation is the single source of truth.** Spec, docs and
  tests live in the same Markdown files you already write — README,
  user guide, spec — not in a parallel test suite that silently rots.
- **Plain English, forgiving grammar.** Steps are recognized by a
  [partial parser](docs/UG.md#partial-parsing): *bbt* picks the keywords
  and backticked arguments it needs, and ignores the rest of the sentence,
  comments included. No rigid grammar, no scripting language — see the
  [grammar reference](docs/grammar.md).
- **No constraint on your documents.** *bbt* only reads the `Scenario`
  and `Example` sections; structure the rest as you want, and use every
  Markdown feature or extension you like — tables, TOCs, footnotes,
  Mermaid diagrams, Marp slides... *bbt* stays out of your way.
- **Debuggable.** Run `bbt --gui` and watch your scenario execute
  step by step in your browser; `bbt explain` shows what *bbt*
  understood from your document, line by line; and failures point
  back to the exact scenario line.
- **CI friendly** — plain exit codes, JUnit output, tags and filters,
  and results badges. Runs on Linux, macOS and Windows.
- **Built for AI-assisted development.** No test-writing phase: the
  agent that writes your documentation can make it executable and run
  it right away. The bbt skill teaches it everything — scenario
  authoring, runs, debugging, CI — and is one command away (see
  [the bbt skill](#the-bbt-skill)).

## Getting started

Install with [Alire](https://alire.ada.dev/) — more options in
[docs/install.md](docs/install.md):

```sh
alr install bbt
```

Then generate the tutorial and a scenario example:

```sh
bbt help tutorial > tutorial.md   # a short, comprehensive tutorial
bbt help example > my_scenario.md # a sample scenario to start from
```

You can also simply add scenarios to your existing README: *bbt* only
reads the `Scenario` and `Example` sections, and leaves everything
else alone.

## The bbt skill

This repository provides an [agent skill](https://agentskills.io) that
teaches AI coding agents (Claude Code, Vibe, Cursor, ...) to write,
run and debug *bbt* scenarios:

```sh
npx skills add LionelDraghi/bbt --skill bbt-skill
```

## Projects using bbt

- Raffle, an Ada compiler with an LLVM backend (not yet public), by Paul Jarret — the first bbt adopter, kudos!
- [CoAP-SPARK](https://github.com/mgrojo/coap_spark) and [alr2appimage](https://github.com/mgrojo/alr2appimage), by Manuel Gomez
- [aclida](https://github.com/adarium-labs/aclida) by Heziode
- [ada_caser](https://github.com/simonjwright/ada_caser) by Simon Wright
- [GRBL parser](https://github.com/RREE/grbl_parser_ada) by Rolf Ebert
- [ArchiCheck](https://github.com/LionelDraghi/ArchiCheck), [smk](https://github.com/LionelDraghi/smk) and [topoproof](https://github.com/LionelDraghi/topoproof), by Lionel Draghi

## Going further

- **Using bbt**: the [User Guide](docs/UG.md), the
  [grammar reference](docs/grammar.md), the [FAQ](docs/faq.md),
  [why use bbt](docs/why_should_i_use_bbt.md), and the
  [examples](https://github.com/LionelDraghi/bbt/tree/main/docs/examples)
  — *bbt* runs them all. Unusual uses too: a
  [course hand-out with its grading suite](docs/usages/cs215_assignment.md)
  and an [executable bug report](docs/usages/gprbuild_167_External_Initialization.md).
- **GUI testing** (experimental, unpublished): the
  [GUI features](docs/gui_features.md) and the
  [capability matrix](docs/gui_matrix.md).
- **Contributing / curious**: the
  [developer guide](docs/dev/developer_guide.md),
  [design discussions](docs/dev/design_discussions.md),
  [how the project started](https://dev.to/lioneldraghi/my-dream-way-of-testing-8m9),
  and [bbt on the web](docs/bbt_on_the_net.md).
- **Community and news**: [discussions](https://github.com/LionelDraghi/bbt/discussions),
  [changelog](docs/changelog.md), and
  [README-Driven Development with bbt](https://dev.to/lioneldraghi/giving-readme-driven-development-superpowers-with-bbt-2a1h).
