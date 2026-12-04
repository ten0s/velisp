---
icon: lucide/wrench
---

# Développement

## Construire le bundle

```bash
npm ci --prefix browser
npm --prefix browser run build
```

## Tester

```bash
npm --prefix browser test
```

Les tests chargent `dist/velisp.min.js` dans un contexte `vm` sans Node,
puis vérifient l'évaluation AutoLISP et les callbacks `host`.

Le workflow `.github/workflows/browser.yml` lance ces commandes sur chaque
push et pull request.

## Construire la documentation

Prérequis : Node.js, npm, Python 3.13 et Zensical.

```bash
npm ci --prefix browser
npm --prefix browser run build
mkdir -p docs/assets
cp dist/velisp.min.js docs/assets/
cp dist/velisp-embed.js docs/assets/
cp dist/velisp-embed-worker.js docs/assets/
cp dist/LICENSE docs/assets/velisp.LICENSE.txt
zensical build --clean
```

Les fichiers `velisp-embed.js` et `velisp-embed-worker.js` alimentent le
composant `<velisp-repl>` de la page [Interpréteur embarqué](embed.md).

Le site est généré dans `site/`. Pour installer Zensical :

```bash
python -m pip install -r docs/requirements.txt
```

Le workflow `.github/workflows/docs.yml` construit le bundle, copie les
fichiers nécessaires dans `docs/assets/`, puis déploie le site sur GitHub
Pages.

Le bac à sable charge CodeMirror 5 depuis jsDelivr pour l'éditeur de code.
Si le CDN est indisponible, le textarea reste utilisable. Le thème est mémorisé
dans `localStorage` (`velisp-editor-theme`), la même clé que le bac à sable du
projet `jsonschema-to-autolisp`.

## Structure

```text
browser/
  entry.js             # API createInterpreter + fonctions web
  shims/               # fs, process, path, os...
  build.mjs            # bundle esbuild
  test/                # tests navigateur
  demo.html            # démo statique
docs/
  index.md
  integration.md
  sandbox.md
  assets/              # JS/CSS du bac à sable
  requirements.txt
src/                   # cœur VeLisp
lib/                   # noyau et bibliothèques Lisp
```

## Licence

Le fork est distribué sous GPL-3.0-or-later. Le bundle et la documentation
doivent conserver la mention de licence et le lien vers le source.
