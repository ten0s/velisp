---
icon: lucide/plug
---

# Intégration dans un projet

Le fork produit un bundle JavaScript autonome qui expose un objet global
`VeLispBrowser`. Il ne nécessite ni Node.js ni installation côté serveur.

## Construire le bundle

```bash
npm ci --prefix browser
npm --prefix browser run build
```

Résultat :

```text
dist/velisp.min.js   # bundle minifié
dist/velisp.js       # version lisible
dist/LICENSE
```

Le bundle contient le parseur ANTLR, le noyau VeLisp, `lib/kernel`,
`lib/velisp` et un système de fichiers virtuel minimal.

## Utilisation simple

```html
<script src="velisp.min.js"></script>
<script>
  const interpreter = VeLispBrowser.createInterpreter()

  console.log(String(interpreter.eval('(+ 1 2)'))) // 3
  console.log(String(interpreter.eval('(strcat "Hello " "World")')))
</script>
```

Chaque interpréteur possède sa propre table de symboles :

```js
const a = VeLispBrowser.createInterpreter()
const b = VeLispBrowser.createInterpreter()

a.eval('(setq x 40)')
console.log(String(b.eval('x'))) // nil
```

## Exécuter du code généré

Les accesseurs produits par `jsonschema-to-autolisp` sont du AutoLISP pur :

```js
const interpreter = VeLispBrowser.createInterpreter()
interpreter.eval(generatedCode)

interpreter.eval('(setq data \'(("name" . "Alice") ("age" . 30)))')
console.log(String(interpreter.eval('(person->name data)'))) // "Alice"
```

Pour injecter une chaîne de données quelconque, échappez les guillemets et
les antislashs, puis utilisez `read` :

```js
const data = '(("name" . "Alice") ("age" . 30))'
const literal = JSON.stringify(data)
interpreter.eval(`(setq data (read ${literal}))`)
```

## Sortie standard

Les primitives `princ`, `print`, `write-line`, etc. écrivent dans
`globalThis.__velisp_stdout`. Réinitialisez la propriété avant une exécution
pour ne récupérer que sa sortie :

```js
globalThis.__velisp_stdout = ''
interpreter.eval('(princ "Bonjour ")')
interpreter.eval('(princ "le monde")')
console.log(globalThis.__velisp_stdout) // Bonjour le monde
```

`globalThis.__velisp_stderr` capture de la même façon les écritures sur la
sortie d'erreur.

## Zensical

Pour une page Zensical, le composant `<velisp-repl>` suffit : un `<textarea>`,
un script à ajouter dans `extra_javascript`, et l'interpréteur est prêt. Voir
[Interpréteur embarqué](embed.md) pour le composant et ses options.

### Navigation instantanée

Zensical active `navigation.instant` : le contenu est remplacé sans recharger
la page ni réexécuter les scripts. Un initialiseur branché uniquement sur
`DOMContentLoaded` ne verra donc pas les blocs insérés lors d'une navigation.
L'intégration peut fonctionner au premier chargement direct puis rester inerte
après un clic depuis une autre page ; un rafraîchissement manuel la remet en
état.

Le composant `<velisp-repl>` gère ce cas : chaque élément s'initialise quand il
est connecté au document. Pour une intégration manuelle, réagissez à
`window.document$` et protégez chaque bloc avec un marqueur :

```js
function initVelisp() {
  document.querySelectorAll("[data-velisp]").forEach((element) => {
    if (element.dataset.velispReady) return
    element.dataset.velispReady = "true"
    // Créez l'interpréteur et branchez les boutons ici.
  })
}

if (window.document$) {
  window.document$.subscribe(initVelisp)
} else {
  document.addEventListener("DOMContentLoaded", initVelisp, { once: true })
}
```

## Web Worker

Pour éviter de bloquer l'interface, placez l'interpréteur dans un worker :

```js
// velisp-worker.js
importScripts('velisp.min.js')

self.onmessage = (event) => {
  const {id, code} = event.data
  try {
    const interpreter = VeLispBrowser.createInterpreter({
      host: {
        alert: (message) =>
          self.postMessage({type: 'action', action: 'alert', message}),
        html: (markup) =>
          self.postMessage({type: 'action', action: 'html', markup}),
      },
    })
    globalThis.__velisp_stdout = ''
    const result = interpreter.eval(code)
    self.postMessage({
      id,
      ok: true,
      result: String(result),
      stdout: globalThis.__velisp_stdout || '',
    })
  } catch (error) {
    self.postMessage({
      id,
      ok: false,
      error: error instanceof Error ? error.message : String(error),
      stdout: globalThis.__velisp_stdout || '',
    })
  }
}
```

Côté page :

```js
const worker = new Worker('velisp-worker.js')

worker.onmessage = ({data}) => {
  if (data.type === 'action') {
    if (data.action === 'alert') window.alert(data.message)
    if (data.action === 'html') {
      iframe.srcdoc = data.markup
      iframe.hidden = false
    }
    return
  }

  if (data.ok) {
    output.textContent = data.result
  } else {
    output.textContent = data.error
  }
}

worker.postMessage({id: 1, code: '(alert "Coucou")'})
```

Prévoyez un timeout côté page : un programme AutoLISP peut boucler
indéfiniment. Terminez le worker et recréez-le si nécessaire.

## Fonctions web

Les fonctions suivantes sont disponibles dans l'interpréteur. Elles ne font
rien si le callback correspondant n'est pas fourni dans `host`.

| Fonction AutoLISP | Callback `host` | Effet |
|---|---|---|
| `(alert "message")` | `alert` | Alerte native |
| `(html "markup")` | `html` | Rend du HTML |
| `(clear-html)` | `clearHtml` | Ferme la sortie HTML |
| `(open-url "https://...")` | `openUrl` | Ouvre un onglet |
| `(set-title "titre")` | `setTitle` | Change le titre |
| `(confetti)` | `confetti` | Confettis |
| `(speak "texte")` | `speak` | Synthèse vocale |
| `(beep)` / `(beep 880)` | `beep` | Bip Web Audio |
| `(vibrate)` / `(vibrate 300)` | `vibrate` | Vibration mobile |
| `(rickroll)` | `rickroll` | Ouvre une vidéo |
| `(lol)` | `lol` | Effet aléatoire |

Exemple de branchement :

```js
const interpreter = VeLispBrowser.createInterpreter({
  host: {
    alert: (message) => window.alert(message),
    html: (markup) => {
      iframe.srcdoc = markup
      iframe.hidden = false
    },
    clearHtml: () => {
      iframe.srcdoc = ''
      iframe.hidden = true
    },
    openUrl: (url) => window.open(url, '_blank', 'noopener'),
    setTitle: (title) => {
      document.title = title
    },
    confetti: () => {
      /* animation */
    },
    speak: (message) =>
      speechSynthesis.speak(new SpeechSynthesisUtterance(message)),
    beep: (frequency) => {
      /* Web Audio */
    },
    vibrate: (duration) => navigator.vibrate?.(duration),
    rickroll: () => window.open('https://www.youtube.com/watch?v=dQw4w9WgXcQ'),
    lol: () => {
      /* effet aléatoire */
    },
  },
})
```

### Ouvrir un onglet

Les navigateurs bloquent souvent `window.open` lorsqu'il n'est pas appelé
directement pendant un clic. Une technique fiable consiste à pré-ouvrir un
onglet vide au moment du clic, puis à le naviguer quand `open-url` est appelé.
Le bac à sable de ce dépôt utilise cette approche.

### HTML

Le HTML fourni par `(html ...)` doit être rendu dans un iframe isolé :

```html
<iframe sandbox="allow-scripts" referrerpolicy="no-referrer"></iframe>
```

Sans `allow-same-origin`, le HTML ne peut pas accéder à la page hôte. Sans
`allow-top-navigation`, il ne peut pas remplacer la page principale.

## Limites

- pas de DCL, ni de `node-gtk` ;
- pas de REPL Node, ni de commande `commander` ;
- pas d'accès au vrai système de fichiers ;
- pas de commandes shell ;
- `load` fonctionne uniquement avec les fichiers Lisp embarqués.

Le cœur AutoLISP et les accesseurs générés n'ont besoin d'aucune de ces
fonctionnalités.

## Mise à jour

Le bundle doit être reconstruit après toute modification de `src/`, `lib/` ou
`browser/` :

```bash
npm --prefix browser run build
npm --prefix browser test
```

Voir [Développement](development.md) pour les commandes de test et de
publication.
