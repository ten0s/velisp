# VeLisp browser build

This directory adds a browser / Web Worker build on top of the regular VeLisp
sources. It does not change the evaluator or the kernel.

## Build

```bash
npm install --prefix browser
npm --prefix browser run build
```

The bundle is written to `dist/velisp.min.js` (and `dist/velisp.js` for
debugging). It is an IIFE exposing `VeLispBrowser`:

```js
const interpreter = VeLispBrowser.createInterpreter()
interpreter.eval('(setq x 40)')
interpreter.eval('(+ x 2)')
```

Open `browser/demo.html` through a static HTTP server to try it.

## What is embedded

- the ANTLR parser and the VeLisp kernel;
- `lib/kernel` and `lib/velisp`;
- a small virtual file system so `load` works.

## What is not available

- DCL and `node-gtk`;
- the Node REPL and `commander` CLI;
- real file system access, temporary files and shell commands;
- `vl-file-*` helpers that need the host file system.

The pure AutoLISP evaluator and the generated accessors do not need any of
these. Applications can inject data with `read`:

```lisp
(setq data (read "(("name" . "Alice"))"))
(person:name data)
```

## Shims

| Module | Purpose |
|---|---|
| `fs` | in-memory files, enough for `load` and `open` |
| `process` | `env`, `cwd`, `platform`, `stdout`, `exit` |
| `path` | `path-browserify` |
| `os` | `EOL`, `tmpdir`, `homedir` |
| `child_process` | explicit error |
| `temp` | no-op |
| `node-gtk` | no-op |
| `util` | minimal `inspect` |

## Licence

VeLisp is GPL-3.0-or-later. The browser bundle is distributed under the same
licence. See `LICENSE` and keep the source available.
