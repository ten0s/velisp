import assert from 'node:assert/strict'
import {readFileSync} from 'node:fs'
import test from 'node:test'
import vm from 'node:vm'

const bundle = readFileSync(
  new URL('../../dist/velisp.min.js', import.meta.url),
  'utf8',
)

const generated = `
(defun jsc_get (obj key / pair)
  (cond
    ((eq obj 'missing) 'missing)
    ((eq obj 'null) 'null)
    ((not (listp obj)) 'missing)
    ((setq pair (assoc key obj)) (cdr pair))
    (T 'missing))
)

(defun person:name (x)
  (jsc_get x "name")
)
(defun person:age (x)
  (jsc_get x "age")
)
`

function lispString(value) {
  return JSON.stringify(value)
}

function createInterpreter() {
  const sandbox = {
    console,
    URL,
    TextEncoder,
    TextDecoder,
    setTimeout,
    clearTimeout,
    queueMicrotask,
  }
  if (typeof performance !== 'undefined') {
    sandbox.performance = performance
  }
  sandbox.globalThis = sandbox
  vm.runInContext(bundle, vm.createContext(sandbox), {
    filename: 'velisp.min.js',
  })
  return sandbox.VeLispBrowser.createInterpreter()
}

test('evalue du code AutoLISP sans Node', () => {
  const interpreter = createInterpreter()
  interpreter.eval(generated)
  interpreter.eval(
    `(setq data (read ${lispString('(("name" . "Alice") ("age" . 30))')}))`,
  )

  assert.equal(String(interpreter.eval('(person:name data)')), '"Alice"')
  assert.equal(String(interpreter.eval('(person:age data)')), '30')
  assert.equal(String(interpreter.eval('(jsc_get data "missing")')), 'MISSING')
  assert.equal(String(interpreter.eval('(not nil)')), 'T')
})

test('propage les sentinelles', () => {
  const interpreter = createInterpreter()
  interpreter.eval(generated)
  interpreter.eval(
    `(setq data (read ${lispString('(("name" . "Alice"))')}))`,
  )

  assert.equal(
    String(interpreter.eval('(jsc_get (jsc_get data "nope") "name")')),
    'MISSING',
  )
})
