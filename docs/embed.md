---
icon: lucide/component
---

# Interpréteur embarqué

Le composant `<velisp-repl>` transforme un simple `<textarea>` en interpréteur
AutoLISP. Le code s'exécute dans un Web Worker et le composant injecte lui-même
son style : aucune feuille de style séparée n'est nécessaire. Il reste
volontairement léger : un `<textarea>`, un bouton, une zone de résultat et une
zone de sortie standard, sans CodeMirror ni dépendance externe.

## Démonstration

<velisp-repl>
  <textarea>
(defun hello (name)
  (princ (strcat "Bonjour " name))
)

(hello "AutoLISP")
  </textarea>
</velisp-repl>

## Dans une page Zensical

Copiez ces fichiers dans `docs/assets/` :

```text
velisp.min.js
velisp-embed.js
velisp-embed-worker.js
```

Ajoutez le composant aux scripts du site :

```toml
extra_javascript = ["assets/velisp-embed.js"]
```

Puis utilisez-le dans n'importe quelle page :

```html
<velisp-repl>
  <textarea>
(princ "Bonjour")
  </textarea>
</velisp-repl>
```

Avec `navigation.instant`, le composant s'initialise automatiquement après
chaque navigation ; aucun code supplémentaire n'est nécessaire.

Le composant ajoute le bouton **Exécuter**, le raccourci
<kbd>Ctrl</kbd>/<kbd>⌘</kbd> + <kbd>Entrée</kbd>, une zone **Résultat** et une
zone **Sortie standard**. Les appels à `princ`, `print` ou `write-line`
apparaissent dans la seconde, tandis que la valeur de l'expression reste
visible dans la première.

Chaque bloc utilise son propre worker et chaque exécution repart d'un
interpréteur neuf : les `setq` ne persistent pas d'une exécution à l'autre. Un
programme est interrompu après 6 secondes. Les fonctions web du bac à sable
(`alert`, `html`, etc.) ne sont pas branchées par défaut.

## Sortie standard

Le panneau **Sortie standard** est un composant `<velisp-stdout>` créé
automatiquement. Il est masqué tant que l'expression n'écrit rien sur la sortie
standard. Pour changer son libellé ou le placer explicitement, ajoutez-le sous
le `<textarea>` :

```html
<velisp-repl>
  <textarea>
(princ "Bonjour")
  </textarea>
  <velisp-stdout data-label="STDOUT"></velisp-stdout>
</velisp-repl>
```

## Préchargement

`data-preload` accepte une liste de fichiers AutoLISP séparés par des virgules
ou des espaces. Ils sont chargés avant le code utilisateur, dans l'ordre :

```html
<velisp-repl data-preload="../assets/embed-preload-1.lsp,../assets/embed-preload-2.lsp">
  <textarea>
(princ (exclaim (greet "AutoLISP")))
  </textarea>
</velisp-repl>
```

<velisp-repl data-preload="../assets/embed-preload-1.lsp,../assets/embed-preload-2.lsp">
  <textarea>
(princ (exclaim (greet "AutoLISP")))
  </textarea>
</velisp-repl>

Les chemins sont relatifs à la page. Les fichiers sont mis en cache par worker ;
si un fichier ne peut pas être chargé, l'erreur indique son URL et le code
utilisateur n'est pas exécuté. Les sorties produites pendant le préchargement
ne sont pas affichées.

## Options

| Attribut | Effet |
|---|---|
| `data-worker` | URL du worker ; par défaut `velisp-embed-worker.js` à côté du script |
| `data-bundle` | URL du bundle ; par défaut `velisp.min.js` à côté du script |
| `data-run-label` | Libellé du bouton, par défaut `Exécuter` |
| `data-status-label` | Texte de statut initial, par défaut `Prêt.` |
| `data-result-label` | Libellé du panneau résultat, par défaut `Résultat` |
| `data-stdout-label` | Libellé du panneau stdout, par défaut `Sortie standard` |
| `data-preload` | Fichiers AutoLISP à charger avant le code, séparés par des virgules ou des espaces |

Exemple avec des assets servis depuis un autre dossier :

```html
<velisp-repl
  data-worker="/assets/velisp/velisp-embed-worker.js"
  data-bundle="/assets/velisp/velisp.min.js"
>
  <textarea>(princ "Bonjour")</textarea>
</velisp-repl>
```

Si le script est chargé depuis un CDN, vérifiez que le worker et le bundle sont
accessibles avec les en-têtes CORS appropriés, ou utilisez `data-worker` et
`data-bundle` pour pointer vers des fichiers locaux.
