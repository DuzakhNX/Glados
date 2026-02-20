# GLaDOS

## Partie I - Interpréteur LISP en Haskell

Un interpréteur simple pour un sous-ensemble du langage LISP écrit en Haskell. Il permet de parser, convertir en AST et évaluer des expressions S-Expressions comme des calculs, des boucles et des fonctions.

## Fonctionnalités

- Parser des expressions S-Expressions (entiers, booléens, symboles, listes, etc.).
- Conversion des S-Expressions en AST.
- Évaluation d'expressions telles que :
  - Opérations arithmétiques : `+`, `-`, `*`, `div`, `mod`.
  - Comparaisons : `<`, `eq?`.
  - Structures de contrôle : `if`, `while`.
  - Définition de variables et fonctions : `define`, `lambda`.
  - Boucles et logiques : `while`, `for`, `and`, `or`.

## Prérequis

- Haskell Stack
- GHC (Glasgow Haskell Compiler)

## Documentation on the syntax
More content on the syntax [here](https://crystal-ink-498.notion.site/Syntaxique-Documentation-for-Cados-11ff485bfe4e80eaaa54f070f658bfb4?pvs=4)
More content on the general documentation [here](https://jumbled-badger-feb.notion.site/GLADOS-1826cf3a2be78043810ae77992431d98)

## Installation

1. Clonez le projet:
   ```bash
   git clone https://github.com/EpitechPromo2027/B-FUN-500-COT-5-2-glados-lois.adonon.git
   cd B-FUN-500-COT-5-2-glados-lois.adonon

2. Construisez le projet:
    ```bash
    stack build

3. Lancez le programme:
    ```bash
    make
    ./glados

4. Lancez le programme:
    ```bash
    stack

5. Exemple d'utilisation
    ```bash
    Glados> (+ 2 3)
    Glados> if #t 1 0
    Glados> (while (< x 3) (define x (+ x 1)))

6. Structure du projet
    ```css
    .
    ├── src
    │   ├── LISP
    │   │   ├── Parser.hs
    │   │   ├── DataType.hs
    │   │   ├── SExprToAst.hs
    │   │   ├── Evaluation
    │   │   │   ├── Builtins.hs
    │   │   │   └── Lambdas.hs
    │   │   └── Interpreter.hs
    ├── test
    │   ├── ParserSpec.hs
    │   ├── SExprToAstSpec.hs
    │   ├── BuiltinsSpec.hs
    │   └── LambdasSpec.hs
    └── app
        └── Main.hs

### Partie II - Compilation vers des instructions bytecode

Le projet étend l'interpréteur LISP en ajoutant une couche de compilation vers un bytecode simple et optimisé, permettant une exécution plus rapide et facilitant l'interopérabilité avec d'autres systèmes.  

---

#### **Fonctionnalités**

1. **Conversion de l'AST en bytecode :**
   - Génération d'instructions simples pour les calculs arithmétiques, les comparaisons, les boucles et les structures conditionnelles.
   - Prise en charge des instructions comme `ADD`, `SUB`, `MUL`, `DIV`, `CMP`, `JMP`, `CALL`.

2. **Écriture et lecture des fichiers bytecode :**
   - Les instructions compilées peuvent être écrites dans un fichier binaire.
   - Les fichiers bytecode peuvent être relus et interprétés.

3. **Optimisation basique :**
   - Suppression des instructions redondantes.
   - Fusion des blocs de conditions et boucles inutilisées.

4. **Exécution directe du bytecode :**
   - Interpréteur intégré pour exécuter le bytecode généré.

---

#### **Exemple d'utilisation**

##### Compilation d'une fonction LISP :

Expression LISP :
```lisp
(define (factorial n)
  (if (< n 2)
      1
      (* n (factorial (- n 1)))))
```

Instructions bytecode générées :
```
PUSH 2
LOAD n
CMP LT
JMP_IF_FALSE 6
PUSH 1
JMP 10
LOAD n
LOAD n
PUSH 1
SUB
CALL factorial
MUL
RET
```

---

#### **Structure du projet**

##### **Dossiers et fichiers principaux :**

```
.
├── src
│   ├── COMPILER
│   │   ├── Parser.hs           -- Parsing des expressions LISP
│   │   ├── DataType.hs         -- Définition des types AST et bytecode
│   │   ├── AstToInstructions.hs -- Conversion AST → bytecode
│   │   ├── WriteByte.hs        -- Gestion des fichiers bytecode
├── test
│   ├── AstToInstructionsSpec.hs -- Tests unitaires pour la conversion bytecode
│   ├── WriteByteSpec.hs        -- Tests unitaires pour l'écriture/lecture de fichiers bytecode
└── app
    └── Main.hs                 -- Point d'entrée pour compiler/exécuter
```

##### **Workflow général** :

1. Parse l’expression LISP avec `COMPILER.Parser`.
2. Convertit l’AST en instructions bytecode avec `COMPILER.AstToInstructions`.
3. Écrit les instructions dans un fichier avec `COMPILER.WriteByte`.
4. Exécute les instructions avec un interpréteur intégré.

---

#### **Test**

Lancez les tests unitaires pour vérifier la validité des modules :
```bash
stack test
```

Exemples de tests couverts :
- Conversion des boucles `while`, des conditions `if` en bytecode.
- Tests d'écriture et lecture des fichiers contenant des instructions.

---

#### **Documentation**
La documentation technique et utilisateur est générée via Haddock et hébergée via GitHub Pages. Consultez la version en ligne ici : [Documentation GlaDos](file:///home/Dora/Tek3/SEMESTRE_5/B-FUN-500-COT-5-2-glados-lois.adonon/GlaDos_Mirror/.stack-work/dist/x86_64-linux-tinfo6/ghc-9.8.4/doc/html/GlaDos/index.html).

---

### **Contributeurs**

| Nom                      | GitHub Handle      |
|---------------------------|--------------------|
| **Bilal Liadi**          | `@MONiyi`         |
| **Boubacar Boulkassoum** | `@DuzakhNX`       |
| **Espoir Agoli-Agbo**    | `@Frijidia`       |
| **Loïs Adonon**          | `@Lois-ADN`       |

---
