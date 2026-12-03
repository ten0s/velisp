---
icon: lucide/flask-conical
---

# Bac à sable

Exécutez du AutoLISP directement dans le navigateur. Le code reste local et
tourne dans un Web Worker ; aucun appel serveur n'est nécessaire.

<div class="vls-sandbox">
  <div class="vls-header">
    <div>
      <h2>Interpréteur VeLisp</h2>
      <p class="vls-intro">
        Écrivez du AutoLISP, puis exécutez-le avec le bouton ou
        <kbd>Ctrl</kbd>/<kbd>⌘</kbd> + <kbd>Entrée</kbd>.
      </p>
    </div>
    <span class="vls-badge">local · Web Worker</span>
  </div>

  <div class="vls-toolbar">
    <button class="vls-example" type="button" data-example="basic">
      Basique
    </button>
    <button class="vls-example" type="button" data-example="web">
      Web
    </button>
    <button class="vls-example" type="button" data-example="html">
      HTML
    </button>
    <button id="vls-clear-code" class="vls-example" type="button">
      Effacer
    </button>
  </div>

  <textarea
    id="vls-code"
    class="vls-code"
    spellcheck="false"
    autocomplete="off"
    aria-label="Code AutoLISP"
  >(defun greet (name)
  (strcat "Hello " name)
)

(greet "AutoLISP")</textarea>

  <div class="vls-actions">
    <button id="vls-run" class="vls-button" type="button">
      Exécuter
    </button>
    <span id="vls-status" class="vls-status">Prêt.</span>
  </div>

  <pre id="vls-output" class="vls-output" aria-live="polite">Prêt.</pre>

  <div id="vls-html" class="vls-html" hidden>
    <div class="vls-html-head">
      <span>HTML généré</span>
      <button id="vls-html-close" class="vls-copy" type="button">
        Fermer
      </button>
    </div>
    <iframe
      id="vls-html-frame"
      class="vls-html-frame"
      sandbox="allow-scripts"
      referrerpolicy="no-referrer"
      title="HTML généré par AutoLISP"
    ></iframe>
  </div>

  <p id="vls-notice" class="vls-notice" hidden></p>
</div>

??? info "Fonctions web"

    Ces fonctions sont optionnelles et branchées par la page hôte.

    | Fonction | Effet |
    |---|---|
    | `(alert "Coucou")` | Alerte native |
    | `(html "<h1>Hello</h1>")` | HTML dans un iframe isolé |
    | `(clear-html)` | Ferme la sortie HTML |
    | `(open-url "https://example.com")` | Ouvre un onglet |
    | `(set-title "LOL")` | Change le titre de l'onglet |
    | `(confetti)` | Confettis |
    | `(speak "Bonjour")` | Synthèse vocale |
    | `(beep)` / `(beep 880)` | Bip Web Audio |
    | `(vibrate)` / `(vibrate 300)` | Vibration mobile |
    | `(rickroll)` | Ouvre une vidéo |
    | `(lol)` | Effet aléatoire |

    Exemple :

    ```lisp
    (alert "Coucou")
    (html "<h1>Bonjour</h1>")
    (confetti)
    ```
