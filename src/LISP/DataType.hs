-- |
-- Module      : LISP.DataType
-- Description : Définition des types de données utilisés par l'interpréteur LISP.
--
-- Ce module contient les types de données principaux de l'interpréteur LISP :
-- - Les S-Expressions (SExpr).
-- - L'Abstract Syntax Tree (AST).
-- - L'environnement pour l'évaluation des expressions.

module LISP.DataType
    ( SExpr(..)
    , Ast(..)
    , Env
    ) where

-- | Représentation des S-Expressions.
data SExpr
    = SInt Int          -- ^ Un entier
    | SSymbol String    -- ^ Un symbole
    | SBool Bool        -- ^ Une valeur booléenne
    | SList [SExpr]     -- ^ Une liste d'expressions
    deriving (Show, Eq)

-- | Représentation de l'Abstract Syntax Tree (AST).
data Ast
    = Define Ast Ast                 -- ^ Définition d'une variable ou fonction.
    | Call Ast [Ast]                 -- ^ Appel d'une fonction avec des arguments.
    | Value SExpr                    -- ^ Valeur brute issue des S-Expressions.
    | Integer Int                    -- ^ Constante entière.
    | Symbol String                  -- ^ Symbole.
    | Boolean Bool                   -- ^ Constante booléenne (#t ou #f).
    | List [Ast]                     -- ^ Liste d'AST.
    | Array [Ast]                    -- ^ Tableau d'AST.
    | If Ast Ast Ast                 -- ^ Structure conditionnelle 'if'.
    | Lambda [String] Ast            -- ^ Définition d'une fonction lambda.
    | Let [(String, Ast)] Ast        -- ^ Déclaration de variables locales (let).
    | Quote SExpr                    -- ^ Citer une expression sans l'évaluer.
    | And [Ast]                      -- ^ Expression logique 'and'.
    | Or [Ast]                       -- ^ Expression logique 'or'.
    | Begin [Ast]                    -- ^ Suite d'instructions (begin).
    | Cond [(Ast, Ast)] (Maybe Ast)  -- ^ Structure conditionnelle 'cond'.
    | Macro String [String] Ast      -- ^ Définition d'une macro.
    | Function String [String] Ast   -- ^ Définition d'une fonction utilisateur.
    | While Ast Ast                  -- ^ Boucle 'while'.
    | For String Ast Ast Ast         -- ^ Boucle 'for'.
    | Module String [String] Ast     -- ^ Déclaration d'un module.
    | Import String                  -- ^ Importation d'un module.
    | TypeCheck Ast String           -- ^ Vérification de type.
    | Try Ast Ast                    -- ^ Bloc 'try/catch' pour gestion des erreurs.
    | None                           -- ^ Représentation d'une valeur vide.
    deriving (Eq)

-- | Instance de la classe 'Show' pour afficher certains AST.
instance Show Ast where
  show (Lambda _ _) = "#\\<procedure\\>"  -- ^ Affichage d'une fonction lambda.
  show (Integer i) = show i              -- ^ Affichage d'une constante entière.
  show (Symbol s) = show s               -- ^ Affichage d'un symbole.
  show (Boolean True) = "#t"             -- ^ Affichage de la valeur booléenne vraie.
  show (Boolean False) = "#f"            -- ^ Affichage de la valeur booléenne fausse.
  show None = ""                         -- ^ Affichage pour une valeur vide.

-- | Représentation de l'environnement pour l'évaluation.
type Env = [(String, Ast)]