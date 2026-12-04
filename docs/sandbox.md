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
        <kbd>Alt</kbd> + <kbd>↑</kbd>/<kbd>↓</kbd> déplace une ligne,
        <kbd>Ctrl</kbd>/<kbd>⌘</kbd> + <kbd>/</kbd> commente.
      </p>
    </div>
    <div class="vls-header-actions">
      <span class="vls-badge">local · Web Worker</span>
      <button
        id="vls-editor-settings"
        class="vls-icon-button"
        type="button"
        aria-label="Thème de l'éditeur"
        aria-expanded="false"
        title="Thème de l'éditeur"
      >
        <svg
          viewBox="0 0 24 24"
          fill="none"
          stroke="currentColor"
          stroke-width="2"
          stroke-linecap="round"
          stroke-linejoin="round"
          aria-hidden="true"
        >
          <path d="M12.22 2h-.44a2 2 0 0 0-2 2v.18a2 2 0 0 1-1 1.73l-.43.25a2 2 0 0 1-2 0l-.15-.08a2 2 0 0 0-2.73.73l-.22.38a2 2 0 0 0 .73 2.73l.15.1a2 2 0 0 1 1 1.72v.51a2 2 0 0 1-1 1.74l-.15.09a2 2 0 0 0-.73 2.73l.22.38a2 2 0 0 0 2.73.73l.15-.08a2 2 0 0 1 2 0l.43.25a2 2 0 0 1 1 1.73V20a2 2 0 0 0 2 2h.44a2 2 0 0 0 2-2v-.18a2 2 0 0 1 1-1.73l.43-.25a2 2 0 0 1 2 0l.15.08a2 2 0 0 0 2.73-.73l.22-.38a2 2 0 0 0-.73-2.73l-.15-.09a2 2 0 0 1-1-1.74v-.51a2 2 0 0 1 1-1.74l.15-.09a2 2 0 0 0 .73-2.73l-.22-.38a2 2 0 0 0-2.73-.73l-.15.08a2 2 0 0 1-2 0l-.43-.25a2 2 0 0 1-1-1.73V4a2 2 0 0 0-2-2z"></path>
          <circle cx="12" cy="12" r="3"></circle>
        </svg>
      </button>
    </div>
  </div>

  <div id="vls-editor-theme-panel" class="vls-theme-panel" hidden>
    <label for="vls-editor-theme">Thème de l'éditeur</label>
    <select id="vls-editor-theme">
      <option value="auto">Auto (clair/sombre)</option>
      <option value="neo">Neo (clair)</option>
      <option value="material-darker">Material Dark</option>
      <option value="dracula">Dracula</option>
      <option value="monokai">Monokai</option>
      <option value="eclipse">Eclipse</option>
    </select>
    <span class="vls-hint">sauvegardé localement</span>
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
  >(defun hello (name)
  (strcat "Bonjour " name)
)

(hello "AutoLISP")</textarea>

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
