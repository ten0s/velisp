/*
 * VeLisp embed worker.
 *
 * Loads the bundle on first use, fetches optional preload files, then evaluates
 * one expression in a fresh interpreter and returns the result and standard
 * output.
 */

let loadedBundle = "";
const preloadCache = new Map();

function loadBundle(bundle) {
  if (loadedBundle === bundle) {
    return;
  }
  importScripts(bundle);
  loadedBundle = bundle;
}

async function loadPreloads(urls) {
  const sources = [];
  for (const url of urls) {
    if (!preloadCache.has(url)) {
      const response = await fetch(url);
      if (!response.ok) {
        throw new Error(`préchargement impossible (${response.status}) : ${url}`);
      }
      preloadCache.set(url, await response.text());
    }
    sources.push({ url, code: preloadCache.get(url) });
  }
  return sources;
}

self.addEventListener("message", async (event) => {
  const { id, code, bundle, preload } = event.data || {};
  try {
    loadBundle(bundle);
    const sources = await loadPreloads(preload || []);
    const interpreter = VeLispBrowser.createInterpreter();
    for (const source of sources) {
      try {
        interpreter.eval(source.code);
      } catch (error) {
        throw new Error(
          `préchargement impossible : ${source.url} : ${
            error instanceof Error ? error.message : error
          }`,
        );
      }
    }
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
