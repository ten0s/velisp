/* Bac à sable VeLisp : exécute du AutoLISP dans un Web Worker. */

const SCRIPT_URL = document.currentScript?.src;
const CODEMIRROR_VERSION = "5.65.16";
const CODEMIRROR_BASE = `https://cdn.jsdelivr.net/npm/codemirror@${CODEMIRROR_VERSION}/`;
const THEME_STORAGE_KEY = "velisp-editor-theme";
const LEGACY_THEME_KEYS = [
  "jsc-sandbox-editor-theme",
  "velisp-sandbox-editor-theme",
];
const EDITOR_THEMES = new Set([
  "auto",
  "neo",
  "material-darker",
  "dracula",
  "monokai",
  "eclipse",
]);

(() => {
  const EXAMPLES = {
    basic: `(defun hello (name)
  (strcat "Bonjour " name)
)

(hello "AutoLISP")`,
    web: `(set-title "VeLisp LOL")
(alert "Coucou depuis AutoLISP")
(confetti)`,
    html: `(html "<h1>Hello depuis AutoLISP</h1><p>Ce HTML est rendu dans un iframe isolé.</p>")`,
  };

  let activeInput = null;
  let cleanup = null;

  function init() {
    const codeInput = document.getElementById("vls-code");
    if (!codeInput) {
      if (cleanup) {
        cleanup();
        cleanup = null;
      }
      activeInput = null;
      return;
    }
    if (codeInput === activeInput) {
      return;
    }
    if (cleanup) {
      cleanup();
      cleanup = null;
    }
    activeInput = codeInput;

    const runButton = document.getElementById("vls-run");
    const clearCodeButton = document.getElementById("vls-clear-code");
    const status = document.getElementById("vls-status");
    const output = document.getElementById("vls-output");
    const htmlPanel = document.getElementById("vls-html");
    const htmlFrame = document.getElementById("vls-html-frame");
    const htmlClose = document.getElementById("vls-html-close");
    const notice = document.getElementById("vls-notice");
    const settingsButton = document.getElementById("vls-editor-settings");
    const themePanel = document.getElementById("vls-editor-theme-panel");
    const themeSelect = document.getElementById("vls-editor-theme");

    if (!settingsButton || !themePanel || !themeSelect) {
      return;
    }

    let worker = null;
    let requestId = 0;
    let pending = null;
    let pendingPopup = null;
    let audioContext = null;
    let htmlObjectUrl = null;
    let codeEditor = null;
    let syncingEditor = false;
    let editorTheme = readStoredTheme();
    themeSelect.value = editorTheme;

    function codeValue() {
      return codeEditor ? codeEditor.getValue() : codeInput.value;
    }

    function setCodeValue(value) {
      if (!codeEditor) {
        codeInput.value = value;
        return;
      }
      syncingEditor = true;
      codeEditor.setValue(value);
      syncingEditor = false;
    }

    function readStoredTheme() {
      try {
        let value = localStorage.getItem(THEME_STORAGE_KEY);
        let migrated = false;
        if (!EDITOR_THEMES.has(value)) {
          for (const key of LEGACY_THEME_KEYS) {
            const legacy = localStorage.getItem(key);
            if (EDITOR_THEMES.has(legacy)) {
              value = legacy;
              migrated = true;
              break;
            }
          }
        }
        const theme = EDITOR_THEMES.has(value) ? value : "auto";
        if (migrated) {
          localStorage.setItem(THEME_STORAGE_KEY, theme);
          for (const key of LEGACY_THEME_KEYS) {
            localStorage.removeItem(key);
          }
        }
        return theme;
      } catch {
        return "auto";
      }
    }

    function storeTheme(value) {
      try {
        localStorage.setItem(THEME_STORAGE_KEY, value);
        for (const key of LEGACY_THEME_KEYS) {
          localStorage.removeItem(key);
        }
      } catch {
        // Le stockage local peut être indisponible en navigation privée.
      }
    }

    function isDarkScheme() {
      const scheme = document.body.getAttribute("data-md-color-scheme");
      if (scheme) {
        return scheme === "slate";
      }
      return window.matchMedia?.("(prefers-color-scheme: dark)").matches ?? false;
    }

    function resolveEditorTheme() {
      const selected = themeSelect.value || "auto";
      if (selected !== "auto") {
        return selected;
      }
      return isDarkScheme() ? "material-darker" : "neo";
    }

    function applyEditorTheme() {
      codeEditor?.setOption("theme", resolveEditorTheme());
    }

    function closeThemePanel() {
      themePanel.hidden = true;
      settingsButton.setAttribute("aria-expanded", "false");
    }

    function setStatus(message, kind = "ready") {
      status.textContent = message;
      status.dataset.kind = kind;
    }

    function setOutput(message, kind = "ready") {
      output.textContent = message;
      output.dataset.kind = kind;
    }

    function loadScript(src) {
      return new Promise((resolve, reject) => {
        const script = document.createElement("script");
        script.src = src;
        script.onload = resolve;
        script.onerror = () => reject(new Error(`Impossible de charger ${src}`));
        document.head.appendChild(script);
      });
    }

    function loadStyle(href) {
      return new Promise((resolve, reject) => {
        const link = document.createElement("link");
        link.rel = "stylesheet";
        link.href = href;
        link.onload = resolve;
        link.onerror = () => reject(new Error(`Impossible de charger ${href}`));
        document.head.appendChild(link);
      });
    }

    function moveLines(cm, direction) {
      const selections = cm.listSelections();
      if (selections.length !== 1) {
        return;
      }

      const selection = selections[0];
      const from = Math.min(selection.anchor.line, selection.head.line);
      const to = Math.max(selection.anchor.line, selection.head.line);
      if (direction < 0 && from === 0) {
        return;
      }
      if (direction > 0 && to === cm.lastLine()) {
        return;
      }

      const block = cm.getRange(
        {line: from, ch: 0},
        {line: to, ch: cm.getLine(to).length},
      );

      cm.operation(() => {
        if (direction < 0) {
          const above = cm.getLine(from - 1);
          cm.replaceRange(
            `${block}\n${above}`,
            {line: from - 1, ch: 0},
            {line: to, ch: cm.getLine(to).length},
            "+move",
          );
        } else {
          const below = cm.getLine(to + 1);
          cm.replaceRange(
            `${below}\n${block}`,
            {line: from, ch: 0},
            {line: to + 1, ch: cm.getLine(to + 1).length},
            "+move",
          );
        }

        const delta = direction < 0 ? -1 : 1;
        cm.setSelection(
          {line: selection.anchor.line + delta, ch: selection.anchor.ch},
          {line: selection.head.line + delta, ch: selection.head.ch},
          {scroll: false},
        );
      });
    }

    async function setupEditor() {
      try {
        const themeFiles = [
          "neo",
          "material-darker",
          "dracula",
          "monokai",
          "eclipse",
        ];
        await Promise.all([
          loadStyle(`${CODEMIRROR_BASE}lib/codemirror.css`),
          ...themeFiles.map((theme) =>
            loadStyle(`${CODEMIRROR_BASE}theme/${theme}.css`),
          ),
        ]);
        await loadScript(`${CODEMIRROR_BASE}lib/codemirror.js`);
        await Promise.all(
          [
            "mode/commonlisp/commonlisp.js",
            "addon/edit/matchbrackets.js",
            "addon/edit/closebrackets.js",
            "addon/edit/trailingspace.js",
            "addon/comment/comment.js",
            "addon/selection/active-line.js",
          ].map((path) => loadScript(`${CODEMIRROR_BASE}${path}`)),
        );

        if (!window.CodeMirror) {
          throw new Error("CodeMirror indisponible");
        }

        codeEditor = window.CodeMirror.fromTextArea(codeInput, {
          theme: "material-darker",
          mode: "text/x-common-lisp",
          lineNumbers: true,
          lineWrapping: true,
          matchBrackets: true,
          autoCloseBrackets: true,
          styleActiveLine: true,
          indentUnit: 2,
          tabSize: 2,
          lineWiseCopyCut: true,
          scrollPastEnd: true,
          showTrailingSpace: true,
          extraKeys: {
            "Ctrl-Enter": () => run(),
            "Cmd-Enter": () => run(),
            "Alt-Up": (cm) => moveLines(cm, -1),
            "Alt-Down": (cm) => moveLines(cm, 1),
            "Ctrl-/": "toggleComment",
            "Cmd-/": "toggleComment",
            "Ctrl-Shift-K": "deleteLine",
            "Cmd-Shift-K": "deleteLine",
          },
        });
        codeEditor.getWrapperElement().classList.add("vls-cm-code");
        applyEditorTheme();
        const schemeObserver = new MutationObserver(applyEditorTheme);
        schemeObserver.observe(document.body, {
          attributes: true,
          attributeFilter: ["data-md-color-scheme"],
        });
        window
          .matchMedia?.("(prefers-color-scheme: dark)")
          ?.addEventListener?.("change", applyEditorTheme);
        requestAnimationFrame(() => codeEditor?.refresh());
      } catch (error) {
        console.warn(
          "Éditeur CodeMirror indisponible, repli sur le textarea.",
          error,
        );
      }
    }

    function htmlDocument(markup) {
      const text = String(markup ?? "");
      if (/^\s*<!doctype/i.test(text) || /<html[\s>]/i.test(text)) {
        return text;
      }
      return `<!doctype html>
<html lang="fr">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <style>
    body {
      background: #fff;
      color: #1d2330;
      font-family: system-ui, sans-serif;
      line-height: 1.5;
      margin: 1rem;
    }
  </style>
</head>
<body>${text}</body>
</html>`;
    }

    function clearHtml() {
      const previous = htmlObjectUrl;
      htmlObjectUrl = null;
      htmlFrame.src = "about:blank";
      htmlPanel.hidden = true;
      if (previous) {
        URL.revokeObjectURL(previous);
      }
    }

    function clearNotice() {
      notice.hidden = true;
      notice.textContent = "";
    }

    function showNotice(text, link) {
      notice.textContent = "";
      notice.append(document.createTextNode(text));
      if (link) {
        notice.append(link);
      }
      notice.hidden = false;
    }

    function renderHtml(markup) {
      if (htmlObjectUrl) {
        URL.revokeObjectURL(htmlObjectUrl);
      }
      htmlObjectUrl = URL.createObjectURL(
        new Blob([htmlDocument(markup)], {type: "text/html"}),
      );
      htmlFrame.src = htmlObjectUrl;
      htmlPanel.hidden = false;
    }

    function preparePopup() {
      if (pendingPopup) {
        pendingPopup.close();
        pendingPopup = null;
      }
      if (!/\(\s*(open-url|rickroll)\b/i.test(codeValue())) {
        return;
      }
      pendingPopup = window.open("about:blank", "_blank");
      if (pendingPopup) {
        pendingPopup.opener = null;
      }
    }

    function openUrl(raw) {
      let target;
      try {
        target = new URL(raw, window.location.href);
      } catch {
        showNotice("URL invalide.");
        return;
      }
      if (target.protocol !== "http:" && target.protocol !== "https:") {
        showNotice("Seules les URL http(s) sont autorisées.");
        return;
      }

      if (pendingPopup) {
        try {
          pendingPopup.location.replace(target.href);
          pendingPopup = null;
          clearNotice();
          return;
        } catch {
          pendingPopup.close();
          pendingPopup = null;
        }
      }

      const popup = window.open(target.href, "_blank", "noopener,noreferrer");
      if (popup) {
        clearNotice();
        return;
      }

      const link = document.createElement("a");
      link.href = target.href;
      link.target = "_blank";
      link.rel = "noopener noreferrer";
      link.textContent = "Ouvrir l'onglet";
      showNotice("Le navigateur a bloqué l'ouverture. ", link);
    }

    function speak(text) {
      if (!("speechSynthesis" in window)) {
        showNotice("La synthèse vocale n'est pas disponible.");
        return;
      }
      window.speechSynthesis.cancel();
      const utterance = new SpeechSynthesisUtterance(text);
      utterance.lang = "fr-FR";
      window.speechSynthesis.speak(utterance);
    }

    function playBeep(frequency = 440) {
      const AudioCtor = window.AudioContext || window.webkitAudioContext;
      if (!AudioCtor) {
        showNotice("Web Audio n'est pas disponible.");
        return;
      }
      if (!audioContext) {
        audioContext = new AudioCtor();
      }
      if (audioContext.state === "suspended") {
        audioContext.resume();
      }

      const now = audioContext.currentTime;
      const oscillator = audioContext.createOscillator();
      const gain = audioContext.createGain();
      oscillator.type = "sine";
      oscillator.frequency.value = Number(frequency) || 440;
      gain.gain.setValueAtTime(0.05, now);
      gain.gain.exponentialRampToValueAtTime(0.0001, now + 0.2);
      oscillator.connect(gain);
      gain.connect(audioContext.destination);
      oscillator.start(now);
      oscillator.stop(now + 0.2);
    }

    function vibrate(duration = 200) {
      if (!navigator.vibrate) {
        showNotice("La vibration n'est pas disponible sur cet appareil.");
        return;
      }
      navigator.vibrate(Math.max(20, Math.min(Number(duration) || 200, 1000)));
    }

    function launchConfetti() {
      const canvas = document.createElement("canvas");
      canvas.className = "vls-confetti";
      document.body.appendChild(canvas);
      const context = canvas.getContext("2d");
      if (!context) {
        canvas.remove();
        return;
      }

      const ratio = window.devicePixelRatio || 1;
      const width = window.innerWidth;
      const height = window.innerHeight;
      canvas.width = width * ratio;
      canvas.height = height * ratio;
      canvas.style.width = `${width}px`;
      canvas.style.height = `${height}px`;
      context.setTransform(ratio, 0, 0, ratio, 0, 0);

      const colors = [
        "#2457d6",
        "#f59e0b",
        "#ef4444",
        "#10b981",
        "#8b5cf6",
        "#ec4899",
      ];
      const particles = Array.from({length: 140}, () => ({
        x: Math.random() * width,
        y: -20 - Math.random() * height * 0.5,
        vx: (Math.random() - 0.5) * 2.2,
        vy: 2 + Math.random() * 3,
        size: 4 + Math.random() * 6,
        rotation: Math.random() * Math.PI,
        spin: (Math.random() - 0.5) * 0.2,
        color: colors[Math.floor(Math.random() * colors.length)],
      }));

      const started = performance.now();
      function frame(now) {
        if (now - started > 2400) {
          canvas.remove();
          return;
        }
        context.clearRect(0, 0, width, height);
        for (const particle of particles) {
          particle.x += particle.vx;
          particle.y += particle.vy;
          particle.vy += 0.06;
          particle.rotation += particle.spin;
          context.save();
          context.translate(particle.x, particle.y);
          context.rotate(particle.rotation);
          context.fillStyle = particle.color;
          context.fillRect(
            -particle.size / 2,
            -particle.size / 4,
            particle.size,
            particle.size / 2,
          );
          context.restore();
        }
        requestAnimationFrame(frame);
      }
      requestAnimationFrame(frame);
    }

    function randomLol() {
      const effects = [
        launchConfetti,
        () => playBeep(880),
        () => {
          document.title = "LOL";
        },
        () => speak("LOL"),
      ];
      effects[Math.floor(Math.random() * effects.length)]();
      if (Math.random() < 0.5) {
        launchConfetti();
      }
    }

    function handleAction(message) {
      try {
        switch (message.action) {
          case "alert":
            window.alert(message.message ?? "");
            break;
          case "html":
            renderHtml(message.markup);
            break;
          case "clear-html":
            clearHtml();
            break;
          case "open-url":
            openUrl(message.url);
            break;
          case "set-title":
            document.title = message.title ?? document.title;
            break;
          case "confetti":
            launchConfetti();
            break;
          case "speak":
            speak(message.message ?? "");
            break;
          case "beep":
            playBeep(message.frequency);
            break;
          case "vibrate":
            vibrate(message.duration);
            break;
          case "rickroll":
            openUrl("https://www.youtube.com/watch?v=dQw4w9WgXcQ");
            break;
          case "lol":
            randomLol();
            break;
          default:
            break;
        }
      } catch (error) {
        setStatus(
          `Action impossible : ${error instanceof Error ? error.message : error}`,
          "error",
        );
      }
    }

    function onWorkerMessage(event) {
      if (event.data?.type === "action") {
        handleAction(event.data);
        return;
      }
      if (!pending || event.data?.id !== pending.id) {
        return;
      }

      const request = pending;
      pending = null;
      clearTimeout(request.timer);
      if (pendingPopup) {
        pendingPopup.close();
        pendingPopup = null;
      }
      if (event.data.ok) {
        setOutput(event.data.result === "" ? "(nil)" : event.data.result, "ok");
        setStatus("Exécution terminée.", "ok");
      } else {
        setOutput(event.data.error || "Erreur VeLisp.", "error");
        setStatus("Échec de l'exécution.", "error");
      }
      runButton.disabled = false;
    }

    function onWorkerError(event) {
      if (pending) {
        clearTimeout(pending.timer);
        pending = null;
      }
      if (pendingPopup) {
        pendingPopup.close();
        pendingPopup = null;
      }
      setOutput(event.message || "Le worker a échoué.", "error");
      setStatus("Échec de l'exécution.", "error");
      if (worker) {
        worker.terminate();
        worker = null;
      }
      runButton.disabled = false;
    }

    function getWorker() {
      if (!worker) {
        const base = SCRIPT_URL || document.baseURI;
        worker = new Worker(new URL("sandbox-worker.js", base));
        worker.addEventListener("message", onWorkerMessage);
        worker.addEventListener("error", onWorkerError);
      }
      return worker;
    }

    function run() {
      const code = codeValue();
      if (!code.trim()) {
        setOutput("Écrivez du code AutoLISP.", "error");
        setStatus("Rien à exécuter.", "error");
        return;
      }

      runButton.disabled = true;
      setStatus("Exécution…", "loading");
      setOutput("Exécution…");
      clearNotice();
      preparePopup();

      const id = ++requestId;
      let current;
      try {
        current = getWorker();
      } catch (error) {
        runButton.disabled = false;
        setOutput(error instanceof Error ? error.message : String(error), "error");
        setStatus("Worker indisponible.", "error");
        return;
      }

      const timer = setTimeout(() => {
        if (!pending || pending.id !== id) {
          return;
        }
        pending = null;
        current.terminate();
        if (worker === current) {
          worker = null;
        }
        if (pendingPopup) {
          pendingPopup.close();
          pendingPopup = null;
        }
        setOutput("Exécution interrompue après 5 secondes.", "error");
        setStatus("Timeout.", "error");
        runButton.disabled = false;
      }, 5000);

      pending = {id, timer};
      current.postMessage({id, code});
    }

    for (const button of document.querySelectorAll(".vls-example")) {
      button.addEventListener("click", () => {
        const name = button.dataset.example;
        if (name && EXAMPLES[name]) {
          setCodeValue(EXAMPLES[name]);
          if (codeEditor) {
            codeEditor.focus();
          } else {
            codeInput.focus();
          }
        }
      });
    }

    codeInput.addEventListener("keydown", (event) => {
      if (event.key === "Enter" && (event.ctrlKey || event.metaKey)) {
        event.preventDefault();
        run();
      }
    });

    runButton.addEventListener("click", run);
    clearCodeButton.addEventListener("click", () => {
      setCodeValue("");
      if (codeEditor) {
        codeEditor.focus();
      } else {
        codeInput.focus();
      }
    });
    htmlClose.addEventListener("click", clearHtml);

    settingsButton.addEventListener("click", (event) => {
      event.stopPropagation();
      const opening = themePanel.hidden;
      themePanel.hidden = !opening;
      settingsButton.setAttribute("aria-expanded", String(opening));
      if (opening) {
        themeSelect.focus();
      }
    });

    themeSelect.addEventListener("change", () => {
      editorTheme = themeSelect.value;
      storeTheme(editorTheme);
      applyEditorTheme();
    });

    document.addEventListener("click", (event) => {
      if (themePanel.hidden) {
        return;
      }
      if (themePanel.contains(event.target) || settingsButton.contains(event.target)) {
        return;
      }
      closeThemePanel();
    });

    document.addEventListener("keydown", (event) => {
      if (event.key === "Escape") {
        closeThemePanel();
      }
    });

    setupEditor();

    cleanup = () => {
      if (pending) {
        clearTimeout(pending.timer);
        pending = null;
      }
      if (pendingPopup) {
        pendingPopup.close();
        pendingPopup = null;
      }
      if (worker) {
        worker.terminate();
        worker = null;
      }
      if (htmlObjectUrl) {
        URL.revokeObjectURL(htmlObjectUrl);
        htmlObjectUrl = null;
      }
    };
  }

  // navigation.instant remplace le contenu sans réexécuter ce script.
  if (window.document$) {
    window.document$.subscribe(() => init());
    requestAnimationFrame(() => init());
  } else if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", init, {once: true});
  } else {
    init();
  }
})();
