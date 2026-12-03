/**
 * Browser entry point for VeLisp.
 *
 * The public API is deliberately tiny:
 *
 *   const interpreter = VeLispBrowser.createInterpreter()
 *   interpreter.eval('(setq x 40)')
 *   interpreter.eval('(+ x 2)')
 *
 * The DCL, REPL, file-system and shell layers are not available. The
 * AutoLISP kernel and the pure Lisp standard library are loaded from the
 * embedded virtual file system.
 */

import './shims/prelude.js'

import {Bool, Int, KFun, Real, Str, ensureType} from '../src/VeLispTypes.js'
import {evaluate} from '../src/VeLispEvaluator.js'
import VeStack from '../src/VeStack.js'
import VeLispContext from '../src/VeLispContext.js'
import VeLispContextIniter from '../src/VeLispContextIniter.js'

const KERNEL = '/lib/kernel/main.lsp'
const LIB = '/lib/velisp/main.lsp'

function stringArg(name, label, args) {
  if (args.length === 0) {
    throw new Error(`${name}: too few arguments`)
  }
  return ensureType(`${name}: \`${label}\``, args[0], [Str]).value()
}

function numberArg(args, index, fallback) {
  if (args.length <= index) {
    return fallback
  }
  const value = args[index]
  if (value instanceof Int || value instanceof Real) {
    return value.value()
  }
  throw new Error('Expected a number')
}

/**
 * Enregistre les fonctions web amusantes du bac à sable.
 *
 * Args:
 *     context: Contexte VeLisp racine.
 *     host: Callbacks fournis par la page hôte.
 */
function registerWebFunctions(context, host) {
  const emit = (name, ...args) => {
    const callback = host[name]
    if (typeof callback === 'function') {
      callback(...args)
    }
  }

  context.setSym('ALERT', new KFun('alert', ['message'], [], (_self, args) => {
    emit('alert', stringArg('alert', 'message', args))
    return new Bool(false)
  }))

  context.setSym('HTML', new KFun('html', ['markup'], [], (_self, args) => {
    emit('html', stringArg('html', 'markup', args))
    return new Bool(false)
  }))

  context.setSym('CLEAR-HTML', new KFun('clear-html', [], [], () => {
    emit('clearHtml')
    return new Bool(false)
  }))

  context.setSym('OPEN-URL', new KFun('open-url', ['url'], [], (_self, args) => {
    emit('openUrl', stringArg('open-url', 'url', args))
    return new Bool(false)
  }))

  context.setSym('SET-TITLE', new KFun('set-title', ['title'], [], (_self, args) => {
    emit('setTitle', stringArg('set-title', 'title', args))
    return new Bool(false)
  }))

  context.setSym('CONFETTI', new KFun('confetti', [], [], () => {
    emit('confetti')
    return new Bool(false)
  }))

  context.setSym('SPEAK', new KFun('speak', ['message'], [], (_self, args) => {
    emit('speak', stringArg('speak', 'message', args))
    return new Bool(false)
  }))

  context.setSym('BEEP', new KFun('beep', ['[frequency]'], [], (_self, args) => {
    emit('beep', numberArg(args, 0, 440))
    return new Bool(false)
  }))

  context.setSym('VIBRATE', new KFun('vibrate', ['[duration]'], [], (_self, args) => {
    emit('vibrate', numberArg(args, 0, 200))
    return new Bool(false)
  }))

  context.setSym('RICKROLL', new KFun('rickroll', [], [], () => {
    emit('rickroll')
    return new Bool(false)
  }))

  context.setSym('LOL', new KFun('lol', [], [], () => {
    emit('lol')
    return new Bool(false)
  }))
}

/**
 * Create an isolated interpreter with its own symbol table.
 *
 * Args:
 *     options: Options optionnelles, dont ``host`` pour les fonctions web.
 *
 * Returns:
 *     Un objet avec ``stack`` et ``eval(code)``.
 */
export function createInterpreter(options = {}) {
  const stack = new VeStack()
  stack.push(new VeLispContext())
  stack.top().callerFile = '__BROWSER__'

  VeLispContextIniter.initWithKernel(stack)
  evaluate(`(load "${KERNEL}")`, stack)
  evaluate(`(load "${LIB}")`, stack)
  registerWebFunctions(stack.top(), options.host || {})

  return {
    stack,
    eval(code) {
      return evaluate(code, stack)
    },
  }
}

export {evaluate}
