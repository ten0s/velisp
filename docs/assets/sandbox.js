/* Bac à sable VeLisp : exécute du AutoLISP dans un Web Worker. */

const SCRIPT_URL = document.currentScript?.src;

(() => {
  const EXAMPLES = {
    basic: `(defun greet (name)
  (strcat "Hello " name)
)

(greet "AutoLISP")`,
    web: `(set-title "VeLisp LOL")
(alert "Coucou depuis AutoLISP")
(confetti)`,
    html: `(html "<h1>Hello depuis AutoLISP</h1><p>Ce HTML est rendu dans un iframe isolé.</p>")`,
  };

  function init() {
    const codeInput = document.getElementById("vls-code");
    if (!codeInput) {
      return;
    }

    const runButton = document.getElementById("vls-run");
    const clearCodeButton = document.getElementById("vls-clear-code");
    const status = document.getElementById("vls-status");
    const output = document.getElementById("vls-output");
    const htmlPanel = document.getElementById("vls-html");
    const htmlFrame = document.getElementById("vls-html-frame");
    const htmlClose = document.getElementById("vls-html-close");
    const notice = document.getElementById("vls-notice");

    let worker = null;
    let requestId = 0;
    let pending = null;
    let pendingPopup = null;
    let audioContext = null;

    function setStatus(message, kind = "ready") {
      status.textContent = message;
      status.dataset.kind = kind;
    }

    function setOutput(message, kind = "ready") {
      output.textContent = message;
      output.dataset.kind = kind;
    }

    function clearHtml() {
      htmlFrame.srcdoc = "";
      htmlPanel.hidden = true;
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
      htmlFrame.srcdoc = String(markup ?? "");
      htmlPanel.hidden = false;
    }

    function preparePopup() {
      if (pendingPopup) {
        pendingPopup.close();
        pendingPopup = null;
      }
      if (!/\(\s*(open-url|rickroll)\b/i.test(codeInput.value)) {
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
      const code = codeInput.value;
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
          codeInput.value = EXAMPLES[name];
          codeInput.focus();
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
      codeInput.value = "";
      codeInput.focus();
    });
    htmlClose.addEventListener("click", clearHtml);
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", init, {once: true});
  } else {
    init();
  }
})();
