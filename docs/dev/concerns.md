# Concerns

This is a lightweight index, not a duplicate issue tracker. Each row
supplies priority, a short label, kind, authoritative link, and status;
the details remain in the authoritative source.

| Priority | Concern | Kind | Source | Status |
|---|---|---|---|---|
| P3 | When Alire stabilizes the binary-crate publishing workflow (alire#227), publish bbt_bin through `alr publish` instead of a direct index edit: until then, installing bbt means building from sources, a long build (gnoga, utilada, termicap, ansiada, and the GUI backends weigh on it again) | Design | [alire#227](https://github.com/alire-project/alire/issues/227), [bin_crate.md](../proposed/bin_crate.md) | Open |
| P3 | The authoring guide should explain stdout vs stderr for the program under test: warnings emitted as normal work (e.g. a binding generator reporting non-bindable constructs) belong on standard output, next to the normal output; standard error is for when the tool is in difficulty (crash, cannot complete). Scenario examples should show both cases | Quality | [authoring.md](../bbt-skill/references/authoring.md) | Open |
| P3 | The authoring guide should make clear that `contains` accepts a fenced block of one or more consecutive expected lines, checked among other lines that have nothing to do with the scenario; and when to prefer `is` with the whole expected output, or `contains` with the few meaningful lines, instead of a single short string that pins nothing (e.g. checking a count without the lines that explain it) | Quality | [authoring.md](../bbt-skill/references/authoring.md) | Open |
| P3 | Add run metadata to JUnit and Markdown reports: platform characterization (at least the GCC target triplet), an optional source/executable ID and dirty flag in JUnit, and optional metadata in Markdown. The ID is supplied on the command line; no Git CLI or dirty-tree reconstruction is required | Design | [run_metadata.md](../proposed/run_metadata.md) | Open |
| P3 | text_utilities has grown a lot (src/text_utilities.ads/.adb, ~1970 lines, 169 spec entries): check the coherence of what it contains — CLI and GUI payload handling, matching/ignoring masking, text normalization — and consider splitting it along the concerns it now mixes | Debt | [text_utilities.ads](../../src/text_utilities.ads) | Open |

## Priority definitions

- P1: blocks normal use, threatens correctness, breaks CI or release,
  or creates material risk;
- P2: important and actionable but not immediately blocking;
- P3: worthwhile maintenance or improvement with limited current impact.

Kinds: Bug, Debt, Design, Quality. The Source column points to the
authoritative place — an issue, a pull request, a proposal, a generated
report. A closed concern is removed or marked closed according to the
project's desired history policy.

The issues formerly indexed here (#2, #6, #9, #11, #15, #32, #37) are
all closed; each remains recorded where it is discussed, in the
feature pages and non-regression scenarios that cite it. The former
generated `issues_index.md` (a `make doc` scan of `Issue #` references)
is retired: grep `Issue #` over `docs/` and `src/` reproduces it on
demand.
