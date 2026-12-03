/**
 * Tiny `util` shim. VeLisp only uses util.inspect in error messages.
 */

export function inspect(value) {
  try {
    return JSON.stringify(value, (_key, item) =>
      typeof item === 'bigint' ? String(item) : item,
    )
  } catch {
    return String(value)
  }
}

export default {inspect}
