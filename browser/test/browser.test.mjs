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

(defun person->name (x)
  (jsc_get x "name")
)
(defun person->age (x)
  (jsc_get x "age")
)
`

function lispString(value) {
  return JSON.stringify(value)
}

function createSandbox(options) {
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
  return {
    sandbox,
    interpreter: sandbox.VeLispBrowser.createInterpreter(options),
  }
}

function createInterpreter(options) {
  return createSandbox(options).interpreter
}

test('evalue du code AutoLISP sans Node', () => {
  const interpreter = createInterpreter()
  interpreter.eval(generated)
  interpreter.eval(
    `(setq data (read ${lispString('(("name" . "Alice") ("age" . 30))')}))`,
  )

  assert.equal(String(interpreter.eval('(person->name data)')), '"Alice"')
  assert.equal(String(interpreter.eval('(person->age data)')), '30')
  assert.equal(String(interpreter.eval('(jsc_get data "missing")')), 'MISSING')
  assert.equal(String(interpreter.eval('(not nil)')), 'T')
})

test('expose les fonctions web de la sandbox', () => {
  const calls = []
  const interpreter = createInterpreter({
    host: {
      alert: (message) => calls.push(['alert', message]),
      html: (markup) => calls.push(['html', markup]),
      clearHtml: () => calls.push(['clear-html']),
      openUrl: (url) => calls.push(['open-url', url]),
      setTitle: (title) => calls.push(['set-title', title]),
      confetti: () => calls.push(['confetti']),
      speak: (message) => calls.push(['speak', message]),
      beep: (frequency) => calls.push(['beep', frequency]),
      vibrate: (duration) => calls.push(['vibrate', duration]),
      rickroll: () => calls.push(['rickroll']),
      lol: () => calls.push(['lol']),
    },
  })

  interpreter.eval('(alert "Coucou")')
  interpreter.eval('(html "<h1>Hello</h1>")')
  interpreter.eval('(clear-html)')
  interpreter.eval('(open-url "https://example.com")')
  interpreter.eval('(set-title "LOL")')
  interpreter.eval('(confetti)')
  interpreter.eval('(speak "Bonjour")')
  interpreter.eval('(beep)')
  interpreter.eval('(vibrate 300)')
  interpreter.eval('(rickroll)')
  interpreter.eval('(lol)')

  assert.deepEqual(calls, [
    ['alert', 'Coucou'],
    ['html', '<h1>Hello</h1>'],
    ['clear-html'],
    ['open-url', 'https://example.com'],
    ['set-title', 'LOL'],
    ['confetti'],
    ['speak', 'Bonjour'],
    ['beep', 440],
    ['vibrate', 300],
    ['rickroll'],
    ['lol'],
  ])
})

test('capture la sortie standard', () => {
  const {interpreter, sandbox} = createSandbox()

  interpreter.eval('(princ "Bonjour ")')
  interpreter.eval('(princ "le monde")')
  interpreter.eval('(print "!")')

  assert.equal(sandbox.__velisp_stdout, 'Bonjour le monde\n"!" ')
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
