/**
 * `url` shim for the browser build.
 *
 * VeRootDir uses fileURLToPath(import.meta.url) to locate package.json.
 * The bundle defines import.meta.url as file:///velisp-browser.js, so the
 * root directory resolves to "/".
 */

export function fileURLToPath(url) {
  const value = String(url)
  if (value.startsWith('file://')) {
    return value.slice('file://'.length).split('?')[0]
  }
  return value
}

export const URL = globalThis.URL

export default {fileURLToPath, URL}
