/*
 * Portable VeLisp interpreter element.
 *
 * Usage:
 *   <velisp-repl>
 *     <textarea>(princ "Bonjour")</textarea>
 *   </velisp-repl>
 *
 * The script injects its styles, creates a worker on first run, and evaluates
 * the textarea contents in an isolated interpreter.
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
velisp-repl .velisp-repl-output {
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

velisp-repl .velisp-repl-output {
  margin: 0.65rem 0 0;
  max-height: 18rem;
  overflow: auto;
  white-space: pre-wrap;
  word-break: break-word;
}

velisp-repl .velisp-repl-output[hidden] {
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

class VelispRepl extends HTMLElement {
  connectedCallback() {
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

    const output = document.createElement("pre");
    output.className = "velisp-repl-output";
    output.setAttribute("aria-live", "polite");
    output.hidden = true;
    this.append(output);

    this._textarea = textarea;
    this._runButton = runButton;
    this._status = status;
    this._output = output;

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

  run() {
    if (this._pending) {
      return;
    }
    const code = this._textarea.value.trim();
    if (!code) {
      this._output.hidden = true;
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
    this._output.hidden = true;
    this._output.textContent = "";
    this._output.dataset.kind = "ready";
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
    worker.postMessage({ id, code, bundle: this.bundleUrl() });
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
      this.show(data.stdout || data.result || "(nil)", "ok");
      this.setStatus(`Exécuté en ${elapsed} ms.`, "ok");
    } else {
      this.show(data.error || "Erreur VeLisp.", "error");
      this.setStatus("Échec de l'exécution.", "error");
    }
  }

  fail(message) {
    if (this._pending) {
      clearTimeout(this._pending.timer);
      this._pending = null;
    }
    this._runButton.disabled = false;
    this.show(message, "error");
    this.setStatus("Échec de l'exécution.", "error");
  }

  show(text, kind) {
    this._output.textContent = text;
    this._output.dataset.kind = kind;
    this._output.hidden = false;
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

if (!customElements.get("velisp-repl")) {
  customElements.define("velisp-repl", VelispRepl);
}

export { VelispRepl };
