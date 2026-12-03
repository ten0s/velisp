/**
 * Browser `os` shim. Only the values used by VeLisp are provided.
 */

export const EOL = '\n'
export const platform = () => 'linux'
export const tmpdir = () => '/tmp'
export const homedir = () => '/home'

export default {
  EOL,
  platform,
  tmpdir,
  homedir,
}
