# bbt_dbg

Optional out-of-process interactive debugger for bbt. The core locates
`bbt_dbg` in `PATH` only for `--gui`; normal runs and `explain` do not
need it.

Build it explicitly after the core:

```sh
make debugger
```

The debugger starts the engine with a hidden loopback control endpoint,
then serves this directory's assets on `127.0.0.1`, ports 8080 to 8099.
The browser client uses Server-Sent Events for engine messages and POST
for execution commands. Engine and browser session tokens are independent
and generated from operating-system entropy.

## Browser assets

- `html/boot.html` is the static debugger layout.
- `js/app.js` implements the SSE/POST client, scenario tree, progress,
  source display and terminal.
- `js/page.js` provides Markdown rendering, source-line highlighting,
  Mermaid diagrams and the folded-tree position marker.
- `js/jquery.min.js` and `js/jstree.min.js` provide the tree widget.
- `js/mermaid.min.js` is the official Mermaid v9 browser bundle (MIT),
  vendored unchanged from https://github.com/mermaid-js/mermaid.
- `js/markdown-it.min.js` is the official markdown-it 15 browser bundle
  (MIT, (c) 2014 Vitaly Puzrin, Alex Kocharin).
- `js/markdown-it-anchor.min.js` is the official markdown-it-anchor 10
  bundle (Unlicense), vendored unchanged from
  https://github.com/valeriangalliat/markdown-it-anchor.
- `css/jstree_themes/` contains the jsTree theme assets.

In a development build, the Ada server reads these files next to the
`bbt_dbg` executable. The `Install` package in `bbt_dbg.gpr` also declares
them as `gprinstall` artifacts under `share/bbt_dbg`; an installed debugger
falls back to `../share/bbt_dbg` relative to its executable. Thus
`alr install bbt_dbg --prefix=<prefix>` produces a self-contained layout:

```text
<prefix>/bin/bbt_dbg
<prefix>/share/bbt_dbg/html/
<prefix>/share/bbt_dbg/js/
<prefix>/share/bbt_dbg/css/
```

No Alire environment variable is needed when the installed executable is
launched by `bbt`. Local builds use the wrapper in `dev_config/`; standalone
Alire builds use their generated `bbt_dbg_config.gpr` at the crate root.

Run the frontend and installed-layout integration tests with:

```sh
make -C bbt_dbg check
```
