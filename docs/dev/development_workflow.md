<!-- omit from toc -->
# Development workflow

This document describes the workflow for normal development tasks.

Its purpose is to keep changes easy to review and ensure that commits contain
a complete, consistent and validated project state.

- [1. Development loop](#1-development-loop)
- [2. Feature and error-message changes](#2-feature-and-error-message-changes)
- [3. Embedded help and generated documentation](#3-embedded-help-and-generated-documentation)
- [4. Review implementation completeness](#4-review-implementation-completeness)
- [5. Clean before owner review](#5-clean-before-owner-review)
- [6. Owner review and approval](#6-owner-review-and-approval)
- [7. Final validation after approval](#7-final-validation-after-approval)
- [8. Stage and review the complete generated state](#8-stage-and-review-the-complete-generated-state)
- [9. Commit, rebase and push](#9-commit-rebase-and-push)
- [10. Design discussions and proposed features](#10-design-discussions-and-proposed-features)


## 1. Development loop

Work on the source files without staging, committing or pushing.

During development, run only the tests directly involved by the change:
typically the feature file you are working on, iterated on until it is
green:

```sh
make -C tests <the test id>
```

where the test id is the prefix of the feature file name (e.g.
`make -C tests B170` for `docs/cli_features/B170_Explain.md`). The
target prints the exact `./bbt` command line it runs: grab it to rerun
or tweak the invocation (e.g. replace `./bbt` with `./bbt explain`, or
add `-d` for debug traces).

A GUI feature id (e.g. `make -C tests G005`) resolves to the witness
stories tagged `[Gnnn]` on their steps (Apps/ToDoMVC/ToDoMVC.md),
and runs them through the gtk4 backend, reusing the backends/Makefile
wiring. To run a single story by file name:
`make -C backends check-gtk4 STORY=add_a_task.md`.

For a change impacting the tools, the examples or the non regression
tests, run the involved suite the same way:

```sh
cd tests && ./bbt ../docs/examples
cd tests && make unit_testing
```

When running tests:

- add `--exclude Windows_Only` on Linux and macOS;
- add `--exclude Unix_Only` on Windows.

Iterate on the involved tests throughout development, and fix failures
before continuing.

When the involved tests are green, and only then, run the complete
validation once:

```sh
make all
```

and then proceed with the sections below, up to the owner review. There
is no point in running the complete validation while an involved test
is still red: fix the red first, validate after.

## 2. Feature and error-message changes

Feature files in `docs/cli_features` are the specification. Follow a BDD
approach when changing a feature or an error-message format.

Never compromise the readability of a scenario for a side purpose. In
particular, a `Given` step is a precondition: do not end a scenario with
a step such as ``- Given there is no `out.version.txt` file`` whose only
purpose is to erase a file created by an earlier step. Files left over
by the commands are removed by the harness: the suites run with
`--cleanup=full`, and a direct run of a single test file should be
invoked with `--cleanup=full` too, so that bbt removes at the end of
each document everything created during the run, whatever created it.

Avoid snapshot testing, especially for generated files. Refer to
`docs/bbt-skill` for the project testing approach.

For every functional change:

1. update the relevant feature files;
2. implement the change;
3. update or add the relevant tests;
4. update the documentation, examples and help text where applicable;
5. add a changelog entry under the current `-dev` version.

Changelog entries must:

- be short;
- announce the user-visible change in one line;
- reference the relevant feature file or issue for details;
- be added at the top of the appropriate list so that the latest entry comes
  first.

The changelog is for users. Do not record changes to the bbt skill itself.

Do not hard-code the current bbt version in examples or generated
documentation. Use a regular expression or a fixed behaviour instead.

When checking tool messages, set the environment consistently:

```gherkin
Given the environment variable LC_ALL is set to C
```

This prevents generated examples and documentation from depending on the
machine or locale.

## 3. Embedded help and generated documentation

Files in `docs/help/` are embedded in bbt at build time through
`External_Initialization`.

After changing embedded help:

1. rebuild bbt before testing the help;
2. regenerate the relevant reference files, including
   `docs/examples/gcc_hello_world.md`;
3. ensure that test B130 passes.

gprbuild does not track non-compilable dependency files such as the
`docs/help/*` texts: a change to the help alone leaves `make build`
reporting that everything is up to date, while the embedded help is
stale. The embedding is performed when compiling the unit declaring
the `External_Initialization` constants (`bbt-cmd_line-put_help.adb`,
compiled into `bbt-cmd_line`). To force the re-embedding, remove:

```text
obj/<profile>/bbt-cmd_line.o
obj/<profile>/bbt-cmd_line.ali
```

Then rebuild.

For any functional evolution, review whether the following files also need to
be updated:

```text
docs/help/tutorial.md
docs/help/example.md
docs/examples/gcc_hello_world.md
```

Fixme comments in `docs/` and `src/` are indexed in:

```text
docs/dev/fixme_index.md
```

The index is regenerated by:

```sh
make doc
```

Remove Fixme comments made obsolete by the change and propose closing the
related issue when appropriate.

When writing Markdown:

- align tables with spaces so that they remain readable as plain text;
- generated files such as `docs/grammar.md` and `docs/keywords.md` are exempt;
- to display a whole step between backticks while preserving inner backticks,
  use a double-backtick code span with a space before the closing delimiter.

## 4. Review implementation completeness

When the relevant tests pass, verify that all impacted project elements are up
to date, including where applicable:

- source files;
- feature files;
- tests;
- documentation;
- embedded help;
- examples;
- changelog;
- Fixme comments and index;
- project and build files;
- generated documentation and indexes.

Review the modified sources critically:

- is the implementation complete?
- is obsolete code left behind?
- should anything be moved or factorised?
- is there duplication that should be removed?
- are comments and documentation still accurate?
- are there unrelated changes?

Do not stage the changes yet. Modified, staged and untracked files must remain
available for review in the editor and through Git tools.

## 5. Clean before owner review

When the development loop is green, run:

```sh
make clean
```

Then inspect the working tree:

```sh
git status
git diff
git diff --staged
```

Review all:

- modified files;
- staged files, if any already existed;
- untracked files.

The repository may contain useful uncommitted changes, but it must not contain
unwanted:

- test artefacts;
- generated temporary outputs;
- debug traces;
- editor files;
- compiler outputs;
- unrelated files.

Check the file system directly, not only `git status`. Git-ignored artefacts
such as `input._`, `expected__` or `cp...` remain invisible to Git.

An artefact here is something a run of yours created, and that the clean
targets cover. A tracked file that differs from HEAD is not one, whatever its
content looks like: it is the change under review, or the owner's work in
progress, which the next section reviews. Remove an artefact at most with
`make clean` — never with `git checkout --`, `git restore`, `git stash`,
`git reset` or `git clean`, which destroy what Git has not recorded.

The suites run with `--cleanup=full`, and bbt removes at the end of each
document every file and dir created during the run, whatever created it:
`make clean` is only a fallback for direct runs of a single test made
without `--cleanup=full`, and for interrupted runs.

If a `--cleanup=full` run leaves an unwanted artefact behind, that is a
bbt bug: fix bbt, do not grow the `clean` target.

## 6. Owner review and approval

The owner reviews the useful modified, staged and untracked files before any
new staging, commit or push.

Present a concise report containing:

- what was changed;
- which tests were run;
- the result of those tests;
- the documentation and changelog updates;
- any generated files that changed;
- the files currently modified, staged or untracked;
- any remaining warning, uncertainty or proposed follow-up.

Then ask explicitly for approval to commit and push, with a final
validation only if something changed since the last complete run
(cf. section 7).

Do not run `git add`, `git commit` or `git push` before receiving this
approval.

## 7. Final validation after approval

The final validation re-runs the complete validation performed before
the owner review (section 1). It is needed only when something that can
change its results — sources, feature files, tests, build or help
files — was modified since that green `make all`, typically after fixes
requested during the review.

If nothing was modified since the `make all` submitted for review, skip
this section and go directly to staging (section 8): re-running
`make all` and `make clean` on an unchanged state adds no information.

When a re-validation is needed, run:

```sh
make all
```

This covers the complete build, SUT, checks and documentation generation.

If any step fails:

1. stop;
2. do not stage, commit or push;
3. report the failure;
4. ask the owner to arbitrate if necessary.

If `make all` succeeds, run:

```sh
make distclean
```

Then inspect the working tree and the file system again:

```sh
git status
git diff
git diff --staged
```

Verify that:

- no unwanted test or build artefact remains;
- no Git-ignored artefact remains on the file system;
- all intended generated results, badges and indexes are present;
- cleanup has not removed a file that must be committed;
- the remaining changes are exactly those intended for the commit.

"Unwanted" keeps its section 5 meaning: what the clean targets remove. A
tracked file that differs from HEAD after `make distclean` is not an artefact
left behind, it is the change under review: it is reported, never deleted, and
removing it needs the owner's decision.

If an unwanted artefact remains, update the cleanup rules and repeat the
necessary validation.

## 8. Stage and review the complete generated state

Once the final validation and cleanup are successful, stage the complete
approved state:

```sh
git add <approved files>
```

The staged state must include all intended generated results, badges, indexes
and documentation produced by the full run.

Do not commit in the middle of the generation chain. For example, committing
after the feature tests alone can freeze inconsistent artefacts, such as:

- a `badge.url` file still containing the bbt placeholder;
- a stale `badge.svg`;
- stale test results, indexes or generated documentation.

Review the exact staged content:

```sh
git status
git diff --staged
```

If the staged state differs from what the owner approved, stop and report the
difference before committing.

## 9. Commit, rebase and push

Create a focused commit describing the approved change:

```sh
git commit
```

Before pushing, synchronise with the remote main branch:

```sh
git pull --rebase origin main
```

The CI may have pushed commits updating test results and badges since the
previous local synchronisation. A plain push may therefore be rejected.

If the rebase conflicts:

- for generated test results, badges and similar generated files, keep the
  local version produced by the latest complete local run;
- for source files, documentation or any non-generated file, stop and ask the
  owner to arbitrate rather than resolving the conflict silently.

After a successful rebase, push:

```sh
git push
```

Do not amend commits, force-push or rewrite published history without explicit
owner approval.

Report:

- the commit created;
- the branch pushed;
- the rebase result;
- the push result;
- any CI checks triggered by the push.

## 10. Design discussions and proposed features

Record design subjects in:

```text
docs/dev/design_discussions.md
```

Use one entry per subject, with one of these statuses:

- under discussion;
- arbitrated.

An arbitrated entry must state:

- the decision;
- the rejected alternatives;
- why they were rejected;
- the pull request or discussion where the subject was elaborated.

The document header contains a table of entries sorted by status, with subjects
under discussion first.

A reference from the source code to a design-discussion entry is welcome when
it helps understanding.

The developer guide contains operational descriptions only. Move discussions
of alternatives and design decisions to `docs/dev/design_discussions.md`.

Record an undecided feature idea in:

```text
docs/proposed
```

Also add an entry to the TDL chapter of:

```text
docs/dev/project_status.md
```

The proposal may be a short description of the need or a complete feature file
with scenarios, ready to move to `docs/cli_features` once the decision is made.
See `docs/proposed/pty.md` as an example.

When a proposed feature is completely implemented, its proposal file
disappears: before deleting it, check that everything useful in it has
been transposed — the behavior and the scenarios to the relevant file
in `docs/cli_features`, the design rationale and the rejected alternatives
to an entry in `docs/dev/design_discussions.md`, and anything else
(help text, changelog, TDL) to its proper place — then update or remove
the TDL entry and any reference pointing to the proposal.