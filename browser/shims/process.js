/**
 * Minimal `process` shim for the browser.
 *
 * VeLisp uses process.env, cwd, platform, argv, stdin/stdout and exit.
 * File-system and shell features are intentionally unavailable; only the
 * pure AutoLISP evaluator is supported.
 */

const env = {
  HOME: '/home',
  PATH: '',
  TMP: '/tmp',
  TEMP: '/tmp',
  VELISP_ROOT: '',
}

const proc = {
  env,
  argv: ['velisp'],
  platform: 'linux',
  cwd: () => '/',
  chdir: () => {},
  exit: (code = 0) => {
    throw new Error(`process.exit(${code}) is not available in the browser`)
  },
  nextTick: (fn) => Promise.resolve().then(fn),
  stdin: {
    fd: 0,
    isTTY: false,
  },
  stdout: {
    fd: 1,
    isTTY: false,
    write: (value) => {
      globalThis.__velisp_stdout =
        (globalThis.__velisp_stdout || '') + String(value)
    },
  },
  stderr: {
    fd: 2,
    isTTY: false,
    write: (value) => {
      globalThis.__velisp_stderr =
        (globalThis.__velisp_stderr || '') + String(value)
    },
  },
}

export default proc
export {env}
export const {
  argv,
  cwd,
  chdir,
  exit,
  nextTick,
  platform,
  stderr,
  stdin,
  stdout,
} = proc
