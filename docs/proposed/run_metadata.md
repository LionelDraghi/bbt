<!-- omit from toc -->
## Feature: execution metadata in JUnit and Markdown reports

Status: proposed, under discussion

References:

- [#4: Test index does not contain any link to the version executed, the platform or when it was run](https://github.com/LionelDraghi/bbt/issues/4)
- [#28: XML reporting for integration with CI/CD platforms](https://github.com/LionelDraghi/bbt/issues/28)

### Problem

BBT can produce JUnit XML and Markdown result indexes, but those files do not
say which source or executable version produced them, nor which platform was
used. This makes it difficult to compare runs for quality or performance KPIs.

The desired metadata has two distinct origins:

- platform and toolchain information, collected by BBT when available;
- a source or executable identifier supplied by the user on the BBT command
  line. It may be a Git commit, an executable version, or any other identifier.

### Proposed behavior

#### 1. Platform characterization in JUnit

When `--junit` is used, add a `<properties>` block inside each `<testsuite>`.
At minimum, include the GCC target triplet when it is available, for example
`x86_64-pc-linux-gnu`, obtained with `gcc -dumpmachine`.

Suggested initial properties:

- `bbt.platform.os`;
- `bbt.platform.process_architecture`;
- `bbt.platform.native_architecture`;
- `bbt.platform.address_size`;
- `bbt.gcc.target` (minimum required platform characterization);
- `bbt.gcc.version` when available.

The `Sysinfo` package is assumed to exist with the typed queries discussed in
the design discussion. Its API is not frozen by this proposal. Optional queries
must have an explicit status for unavailable or unsupported information; an
ordinary absence of information must not make report generation fail.

The platform block is proposed as a default JUnit behavior. If a value cannot
be determined, the corresponding property may be omitted or have an explicit
`unknown` value, according to the final schema decision.

#### 2. Source or executable tag in JUnit

Add command-line options, with provisional names:

- `--source-id <tag>`: include the caller-provided identifier as
  `bbt.source.id`;
- `--source-dirty`: include source dirty state information.

The identifier is supplied by the user. BBT must not invoke Git, require
libgit2, or reconstruct the exact state of a dirty working tree. A dirty flag
may be emitted only when requested; it must not be guessed from the current
working tree.

The exact option names and whether dirty state is a boolean option with an
optional value remain to be arbitrated.

#### 3. Optional metadata in Markdown

Add a command-line option, provisionally named `--markdown-metadata`, to add a
run metadata section to Markdown result output.

When the option is absent, Markdown output must remain unchanged. When it is
present, the section may contain the same platform fields and, when supplied,
the source identifier and dirty state.

### Example

JUnit properties, inside a testsuite:

```xml
<testsuite name="example" tests="1" failures="0" errors="0" skipped="0">
  <properties>
    <property name="bbt.platform.os" value="Linux"/>
    <property name="bbt.platform.architecture" value="X86_64"/>
    <property name="bbt.gcc.target" value="x86_64-pc-linux-gnu"/>
    <property name="bbt.source.id" value="09170db"/>
    <property name="bbt.source.dirty" value="true"/>
  </properties>
  <!-- testcases -->
</testsuite>
```

Optional Markdown section:

```markdown
## Run metadata

- OS: Linux
- Architecture: X86_64
- GCC target: x86_64-pc-linux-gnu
- Source ID: 09170db
- Source dirty: true
```

### Non-goals

- No Git CLI or libgit2 dependency;
- no exact reconstruction of a dirty source tree;
- no mandatory CPU, memory, or other expensive queries;
- no change to scenario execution semantics.

### Validation to add

- JUnit remains schema-compatible, with properties inside `testsuite`;
- platform properties are present when available, including GCC target;
- source properties are emitted only when their options are supplied;
- Markdown is unchanged without its option and contains metadata with it;
- missing or unsupported information does not fail a run;
- XML escaping, CLI help, and invalid option handling are covered;
- the JUnit feature scenarios and Markdown golden outputs are updated.

### Open questions

- Final names and syntax of the command-line options;
- whether the dirty flag has an optional boolean value or is a simple switch;
- whether platform characterization is always enabled or also optional;
- final property names and behavior on non-GCC toolchains.
