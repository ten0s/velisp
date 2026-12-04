/*
 * Portable VeLisp interpreter element.
 *
 * Usage:
 *   <velisp-repl>
 *     <textarea>(princ "Bonjour")</textarea>
 *   </velisp-repl>
 *
 * The script injects its styles, creates a worker on first run, and evaluates
 * the textarea contents in an isolated interpreter. Optional files listed in
 * `data-preload` are loaded before the user code.
 */

const SCRIPT_URL = document.currentScript?.src || "";
const BASE_URL = SCRIPT_URL || document.baseURI;
const STYLE_ID = "velisp-repl-styles";
const RUN_TIMEOUT = 6000;

const STYLES = `
velisp-repl,
.velisp-repl {
  display: block;
  margin: 1rem 0;
}

velisp-repl .velisp-repl-toolbar {
  align-items: center;
  display: flex;
  gap: 0.75rem;
  margin-bottom: 0.55rem;
}

velisp-repl .velisp-repl-run {
  background: var(--md-primary-fg-color, #2457d6);
  border: 1px solid var(--md-primary-fg-color, #2457d6);
  border-radius: 0.3rem;
  color: var(--md-primary-bg-color, #fff);
  cursor: pointer;
  font: inherit;
  font-size: 0.8rem;
  font-weight: 700;
  padding: 0.45rem 0.9rem;
}

velisp-repl .velisp-repl-run:disabled {
  cursor: wait;
  opacity: 0.65;
}

velisp-repl .velisp-repl-status {
  color: var(--md-default-fg-color--light, #667085);
  font-size: 0.78rem;
}

velisp-repl .velisp-repl-status[data-kind="error"] {
  color: #c62828;
}

velisp-repl .velisp-repl-code,
velisp-repl .velisp-repl-output,
velisp-repl .velisp-repl-stdout {
  background: var(--md-code-bg-color, #f5f6f8);
  border: 1px solid var(--md-default-fg-color--lightest, #d6d9e0);
  border-radius: 0.35rem;
  box-sizing: border-box;
  color: var(--md-default-fg-color, #1d2330);
  font-family: var(--md-code-font-family, ui-monospace, monospace);
  font-size: 0.8rem;
  line-height: 1.5;
  padding: 0.75rem;
  width: 100%;
}

velisp-repl .velisp-repl-code {
  min-height: 8rem;
  resize: vertical;
}

velisp-repl .velisp-repl-output-block,
velisp-stdout {
  display: block;
  margin-top: 0.65rem;
}

velisp-repl .velisp-repl-output-block[hidden],
velisp-repl velisp-stdout[hidden] {
  display: none;
}

velisp-repl .velisp-repl-output-label {
  color: var(--md-default-fg-color--light, #667085);
  display: block;
  font-size: 0.62rem;
  font-weight: 700;
  letter-spacing: 0.04em;
  margin-bottom: 0.3rem;
  text-transform: uppercase;
}

velisp-repl .velisp-repl-output,
velisp-repl .velisp-repl-stdout {
  margin: 0;
  max-height: 18rem;
  overflow: auto;
  white-space: pre-wrap;
  word-break: break-word;
}

velisp-repl .velisp-repl-output[hidden],
velisp-repl .velisp-repl-stdout[hidden] {
  display: none;
}

velisp-repl .velisp-repl-output[data-kind="error"] {
  color: #c62828;
}
`;

function injectStyles() {
  if (document.getElementById(STYLE_ID)) {
    return;
  }
  const style = document.createElement("style");
  style.id = STYLE_ID;
  style.textContent = STYLES;
  document.head.append(style);
}

function resolveUrl(value, fallback) {
  return new URL(value || fallback, BASE_URL).href;
}

if (window.document$) {
  window.document$.subscribe(() => injectStyles());
} else if (document.readyState === "loading") {
  document.addEventListener("DOMContentLoaded", injectStyles, { once: true });
} else {
  injectStyles();
}

class VelispStdout extends HTMLElement {
  connectedCallback() {
    this.ensure();
  }

  ensure() {
    if (this._ready) {
      return;
    }
    this._ready = true;
    this.classList.add("velisp-stdout");

    const label = document.createElement("span");
    label.className = "velisp-repl-output-label";
    label.textContent = this.getAttribute("data-label") || "Sortie standard";

    const output = document.createElement("pre");
    output.className = "velisp-repl-stdout";
    output.setAttribute("aria-live", "polite");

    this.replaceChildren(label, output);
    this.hidden = true;
    this._output = output;
  }

  set text(value) {
    this.ensure();
    this._output.textContent = String(value ?? "");
    this.hidden = !value;
  }
}

class VelispRepl extends HTMLElement {
  connectedCallback() {
    // Appelé aussi quand navigation.instant insère un nouveau bloc.
    if (this._ready || this._scheduled) {
      return;
    }
    if (this.querySelector("textarea")) {
      this.initialize();
      return;
    }

    this._scheduled = true;
    const start = () => {
      this._scheduled = false;
      if (this.isConnected) {
        this.initialize();
      }
    };
    if (document.readyState === "loading") {
      document.addEventListener("DOMContentLoaded", start, { once: true });
    } else {
      requestAnimationFrame(start);
    }
  }

  initialize() {
    if (this._ready) {
      return;
    }

    injectStyles();
    this._ready = true;
    this._requestId = 0;
    this._pending = null;
    this._worker = null;

    let textarea = this.querySelector("textarea");
    if (!textarea) {
      textarea = document.createElement("textarea");
      this.append(textarea);
    }
    textarea.classList.add("velisp-repl-code");
    textarea.spellcheck = false;
    textarea.autocomplete = "off";
    if (!textarea.getAttribute("aria-label")) {
      textarea.setAttribute("aria-label", "Code AutoLISP");
    }
    textarea.value = textarea.value.trim();

    const toolbar = document.createElement("div");
    toolbar.className = "velisp-repl-toolbar";

    const runButton = document.createElement("button");
    runButton.type = "button";
    runButton.className = "velisp-repl-run";
    runButton.textContent = this.getAttribute("data-run-label") || "Exécuter";

    const status = document.createElement("span");
    status.className = "velisp-repl-status";
    status.setAttribute("aria-live", "polite");
    status.textContent = this.getAttribute("data-status-label") || "Prêt.";

    toolbar.append(runButton, status);
    this.insertBefore(toolbar, textarea);

    const resultBlock = document.createElement("div");
    resultBlock.className = "velisp-repl-output-block";
    resultBlock.hidden = true;

    const resultLabel = document.createElement("span");
    resultLabel.className = "velisp-repl-output-label";
    resultLabel.textContent = this.getAttribute("data-result-label") || "Résultat";

    const result = document.createElement("pre");
    result.className = "velisp-repl-output";
    result.setAttribute("aria-live", "polite");
    result.hidden = true;

    resultBlock.append(resultLabel, result);
    textarea.after(resultBlock);

    let stdout = this.querySelector("velisp-stdout");
    if (!stdout) {
      stdout = document.createElement("velisp-stdout");
      stdout.setAttribute(
        "data-label",
        this.getAttribute("data-stdout-label") || "Sortie standard",
      );
      this.append(stdout);
    }
    stdout.ensure();

    this._textarea = textarea;
    this._runButton = runButton;
    this._status = status;
    this._resultBlock = resultBlock;
    this._result = result;
    this._stdout = stdout;

    runButton.addEventListener("click", () => this.run());
    textarea.addEventListener("keydown", (event) => {
      if (event.key === "Enter" && (event.ctrlKey || event.metaKey)) {
        event.preventDefault();
        this.run();
      }
    });
  }

  disconnectedCallback() {
    this._stopWorker();
  }

  workerUrl() {
    return resolveUrl(
      this.getAttribute("data-worker"),
      "velisp-embed-worker.js",
    );
  }

  bundleUrl() {
    return resolveUrl(this.getAttribute("data-bundle"), "velisp.min.js");
  }

  preloadUrls() {
    return (this.getAttribute("data-preload") || "")
      .split(/[\s,]+/)
      .map((value) => value.trim())
      .filter(Boolean)
      .map((value) => new URL(value, document.baseURI).href);
  }

  run() {
    if (this._pending) {
      return;
    }
    const code = this._textarea.value.trim();
    if (!code) {
      this._resultBlock.hidden = true;
      this._stdout.text = "";
      this.setStatus("Le code est vide.", "error");
      return;
    }

    let worker;
    try {
      worker = this.ensureWorker();
    } catch (error) {
      this.fail(
        `Impossible de démarrer l'interpréteur : ${error instanceof Error ? error.message : error}`,
      );
      return;
    }

    this._runButton.disabled = true;
    this._resultBlock.hidden = true;
    this._result.textContent = "";
    this._result.dataset.kind = "ready";
    this._stdout.text = "";
    this.setStatus("Exécution…", "loading");

    const id = ++this._requestId;
    const started = performance.now();
    const timer = setTimeout(() => {
      if (!this._pending || this._pending.id !== id) {
        return;
      }
      this._pending = null;
      this._stopWorker();
      this.fail("Interprétation interrompue après 6 secondes.");
    }, RUN_TIMEOUT);

    this._pending = { id, started, timer };
    worker.postMessage({
      id,
      code,
      bundle: this.bundleUrl(),
      preload: this.preloadUrls(),
    });
  }

  ensureWorker() {
    if (this._worker) {
      return this._worker;
    }
    const worker = new Worker(this.workerUrl());
    worker.addEventListener("message", (event) => this.receive(event));
    worker.addEventListener("error", (event) => {
      this.fail(event.message || "Le worker VeLisp a échoué.");
    });
    this._worker = worker;
    return worker;
  }

  receive(event) {
    const data = event.data || {};
    if (!this._pending || this._pending.id !== data.id) {
      return;
    }

    const elapsed = Math.max(
      0,
      Math.round(performance.now() - this._pending.started),
    );
    clearTimeout(this._pending.timer);
    this._pending = null;
    this._runButton.disabled = false;

    if (data.ok) {
      this.showResult(data.result === "" ? "(nil)" : data.result, "ok");
      this._stdout.text = data.stdout || "";
      this.setStatus(`Exécuté en ${elapsed} ms.`, "ok");
    } else {
      this.showResult(data.error || "Erreur VeLisp.", "error");
      this._stdout.text = data.stdout || "";
      this.setStatus("Échec de l'exécution.", "error");
    }
  }

  fail(message) {
    if (this._pending) {
      clearTimeout(this._pending.timer);
      this._pending = null;
    }
    this._runButton.disabled = false;
    this.showResult(message, "error");
    this._stdout.text = "";
    this.setStatus("Échec de l'exécution.", "error");
  }

  showResult(text, kind) {
    this._result.textContent = text;
    this._result.dataset.kind = kind;
    this._result.hidden = false;
    this._resultBlock.hidden = false;
  }

  setStatus(text, kind = "ready") {
    this._status.textContent = text;
    this._status.dataset.kind = kind;
  }

  _stopWorker() {
    if (this._pending) {
      clearTimeout(this._pending.timer);
      this._pending = null;
    }
    if (this._worker) {
      this._worker.terminate();
      this._worker = null;
    }
    if (this._runButton) {
      this._runButton.disabled = false;
    }
  }
}

if (!customElements.get("velisp-stdout")) {
  customElements.define("velisp-stdout", VelispStdout);
}

if (!customElements.get("velisp-repl")) {
  customElements.define("velisp-repl", VelispRepl);
}

export { VelispRepl, VelispStdout };
