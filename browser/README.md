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

The build also writes `dist/velisp-embed.js` and
`dist/velisp-embed-worker.js`, a drop-in `<velisp-repl>` component for
documentation pages. Copy those files and `velisp.min.js` next to each other,
load `velisp-embed.js`, and use:

```html
<velisp-repl>
  <textarea>
(princ "Bonjour")
  </textarea>
</velisp-repl>
```

The component injects its own CSS, creates a worker on first run, and keeps
the expression result and standard output in separate panels. Files listed in
`data-preload` are fetched and evaluated before the code. See
[`docs/embed.md`](../docs/embed.md) for the Zensical configuration and
options.

Open `browser/demo.html` through a static HTTP server to try it.

## Host functions

The browser build exposes a few AutoLISP helpers for web interactions. They do
nothing unless the host page provides callbacks:

```js
const interpreter = VeLispBrowser.createInterpreter({
  host: {
    alert: (message) => window.alert(message),
    html: (markup) => { /* render markup */ },
    clearHtml: () => { /* clear the HTML panel */ },
    openUrl: (url) => window.open(url, '_blank', 'noopener'),
    setTitle: (title) => { document.title = title },
    confetti: () => { /* ... */ },
    speak: (message) => speechSynthesis.speak(new SpeechSynthesisUtterance(message)),
    beep: (frequency) => { /* Web Audio */ },
    vibrate: (duration) => navigator.vibrate?.(duration),
    rickroll: () => window.open('https://www.youtube.com/watch?v=dQw4w9WgXcQ'),
    lol: () => { /* random effect */ },
  },
})
```

AutoLISP names: `alert`, `html`, `clear-html`, `open-url`, `set-title`,
`confetti`, `speak`, `beep`, `vibrate`, `rickroll`, `lol`.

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
(person->name data)
```

## Standard output

`princ`, `print`, `write-line` and the other output primitives append their
text to `globalThis.__velisp_stdout`. Reset that property before evaluating an
expression if you only want the output of that expression:

```js
globalThis.__velisp_stdout = ''
interpreter.eval('(princ "Bonjour")')
console.log(globalThis.__velisp_stdout) // Bonjour
```

`globalThis.__velisp_stderr` captures writes to stderr in the same way.

## Shims

| Module | Purpose |
|---|---|
| `fs` | in-memory files for `load`/`open`, plus stdout/stderr capture |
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
