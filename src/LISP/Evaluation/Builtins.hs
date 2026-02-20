-- |
-- Module      : LISP.Evaluation.Builtins
-- Description : Implémentation des fonctions de base pour l'interpréteur LISP.
--
-- Ce module fournit une implémentation des builtins
-- pour l'interpréteur LISP, comme les opérations arithmétiques, les comparaisons
-- et la vérification d'égalité.

module LISP.Evaluation.Builtins (apply) where

import LISP.DataType

-- | Applique une fonction builtin à une liste d'arguments AST.
--
-- Les fonctions supportées incluent :
-- - **"+"** : Additionne deux entiers.
-- - **"-"** : Soustrait deux entiers.
-- - **"*"** : Multiplie deux entiers.
-- - **"div"** : Effectue la division entière, avec gestion de la division par zéro.
-- - **"mod"** : Calcule le reste de la division entière (modulo), avec gestion de la division par zéro.
-- - **"eq?"** : Compare deux entiers pour vérifier leur égalité.
-- - **"<"** : Compare deux entiers pour vérifier si le premier est strictement inférieur au second.
--
-- ==== Paramètres
-- - 'String' : Le nom de la fonction à appliquer.
-- - '[Ast]' : Une liste d'AST représentant les arguments de la fonction.
--
-- ==== Retour
-- Retourne un 'Right Ast' contenant le résultat de l'opération,
-- ou un 'Left String' contenant un message d'erreur si l'application échoue.
--
-- ==== Exemples
--
-- >>> apply "+" [Integer 2, Integer 3]
-- Right (Integer 5)
--
-- >>> apply "div" [Integer 10, Integer 0]
-- Left "Bad division"
--
-- >>> apply "unknown" [Integer 1, Integer 2]
-- Left "The function you're trying to apply (unknown) doesn't exist in the env"
apply :: String -> [Ast] -> Either String Ast
apply "+" [Integer x, Integer y] = Right (Integer (x + y))  -- Addition
apply "-" [Integer x, Integer y] = Right (Integer (x - y))  -- Soustraction
apply "*" [Integer x, Integer y] = Right (Integer (x * y))  -- Multiplication

-- Division entière avec vérification de la division par zéro.
apply "div" [Integer x, Integer y] 
    | y == 0    = Left "Bad division"
    | otherwise = Right (Integer (x `div` y))

-- Modulo avec vérification de la division par zéro.
apply "mod" [Integer x, Integer y] 
    | y == 0    = Left "Bad modulo"
    | otherwise = Right (Integer (x `mod` y))

-- Comparaison d'égalité pour les entiers.
apply "eq?" [Integer x, Integer y] = Right (Boolean (x == y))

-- Comparaison strictement inférieure pour les entiers.
apply "<" [Integer x, Integer y] = Right (Boolean (x < y))

-- Comparaison strictement supérieure pour les entiers.
apply ">" [Integer x, Integer y] = Right (Boolean (x > y))

-- Comparaison strictement inférieure ou égal pour les entiers.
apply "<=" [Integer x, Integer y] = Right (Boolean (x <= y))

-- Renvoie le premier élément d'une liste.
apply "head" [List (x : _)] = Right x
apply "head" [List []] = Left "Error: head called on an empty list"
apply "head" _ = Left "Error: head expects a list argument"

-- Gestion des fonctions inconnues.
apply err _ = Left $ "The function you're trying to apply (" ++ err ++ ") doesn't exist in the env"