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

import {evaluate} from '../src/VeLispEvaluator.js'
import VeStack from '../src/VeStack.js'
import VeLispContext from '../src/VeLispContext.js'
import VeLispContextIniter from '../src/VeLispContextIniter.js'

const KERNEL = '/lib/kernel/main.lsp'
const LIB = '/lib/velisp/main.lsp'

/**
 * Create an isolated interpreter with its own symbol table.
 *
 * Returns:
 *     Un objet avec ``stack`` et ``eval(code)``.
 */
export function createInterpreter() {
  const stack = new VeStack()
  stack.push(new VeLispContext())
  stack.top().callerFile = '__BROWSER__'

  VeLispContextIniter.initWithKernel(stack)
  evaluate(`(load "${KERNEL}")`, stack)
  evaluate(`(load "${LIB}")`, stack)

  return {
    stack,
    eval(code) {
      return evaluate(code, stack)
    },
  }
}

export {evaluate}
