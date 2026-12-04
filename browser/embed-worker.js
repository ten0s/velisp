/*
 * VeLisp embed worker.
 *
 * Loads the bundle on first use, evaluates one expression in a fresh
 * interpreter, and returns the result and standard output.
 */

let loadedBundle = "";

function loadBundle(bundle) {
  if (loadedBundle === bundle) {
    return;
  }
  importScripts(bundle);
  loadedBundle = bundle;
}

self.addEventListener("message", (event) => {
  const { id, code, bundle } = event.data || {};
  try {
    loadBundle(bundle);
    const interpreter = VeLispBrowser.createInterpreter();
    globalThis.__velisp_stdout = "";
    const result = interpreter.eval(code);
    self.postMessage({
      id,
      ok: true,
      result: String(result),
      stdout: globalThis.__velisp_stdout || "",
    });
  } catch (error) {
    self.postMessage({
      id,
      ok: false,
      error: error instanceof Error ? error.message : String(error),
      stdout: globalThis.__velisp_stdout || "",
    });
  }
});
