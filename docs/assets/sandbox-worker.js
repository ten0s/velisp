/*
 * Worker du bac à sable VeLisp.
 *
 * Évalue le code reçu, puis renvoie le résultat ou une erreur. Les fonctions
 * web sont transmises à la page hôte via des messages de type "action".
 */

/* global VeLispBrowser */
importScripts("velisp.min.js");

function sendAction(action, payload = {}) {
  self.postMessage({type: "action", action, ...payload});
}

function evaluate(code) {
  const interpreter = VeLispBrowser.createInterpreter({
    host: {
      alert: (message) => sendAction("alert", {message}),
      html: (markup) => sendAction("html", {markup}),
      clearHtml: () => sendAction("clear-html"),
      openUrl: (url) => sendAction("open-url", {url}),
      setTitle: (title) => sendAction("set-title", {title}),
      confetti: () => sendAction("confetti"),
      speak: (message) => sendAction("speak", {message}),
      beep: (frequency) => sendAction("beep", {frequency}),
      vibrate: (duration) => sendAction("vibrate", {duration}),
      rickroll: () => sendAction("rickroll"),
      lol: () => sendAction("lol"),
    },
  })
  return String(interpreter.eval(code))
}

self.addEventListener("message", (event) => {
  const {id, code} = event.data || {}
  try {
    self.postMessage({id, ok: true, result: evaluate(code)})
  } catch (error) {
    self.postMessage({
      id,
      ok: false,
      error: error instanceof Error ? error.message : String(error),
    })
  }
})
