/**
 * `temp` shim. Temporary files are not used by the browser build.
 */

const temp = {
  track: () => {},
  path: (value) => value || '/tmp/velisp',
  open: () => '/tmp/velisp',
  mkdir: () => '/tmp',
  cleanup: () => {},
}

export default temp
