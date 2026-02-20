-- |
-- Module      : LISP.Interpreter
-- Description : Interface principale pour l'interpréteur LISP.
--
-- Ce module implémente la boucle pour l'interpréteur LISP.
-- Il permet d'analyser, de convertir et d'exécuter des expressions S-Expressions.

module LISP.Interpreter (interpreter, traitLine) where

import System.IO (hFlush, stdout)
import LISP.Parser (manageLines, parseStringToSExpr)
import LISP.SExprToAst (sexprToAst)
import LISP.Evaluation.Lambdas
import LISP.DataType

-- | Traite une ligne d'entrée utilisateur.
--
-- Cette fonction effectue les étapes suivantes :
-- 1. Parse la ligne pour en extraire une S-Expression.
-- 2. Convertit la S-Expression en AST.
-- 3. Évalue l'AST dans l'environnement courant.
-- 4. Affiche le résultat ou les erreurs éventuelles.
--
-- ==== Paramètres
-- - 'line' : La ligne d'entrée utilisateur sous forme de chaîne.
-- - 'env'  : L'environnement courant d'exécution.
--
-- ==== Retour
-- Retourne le nouvel environnement mis à jour après l'exécution.
traitLine :: String -> Env -> IO (Env)
traitLine line env = do
    case parseStringToSExpr line of
        Left err -> do
            print err
            return env
        Right sexpr -> case sexprToAst sexpr of
            Left s -> do
                print s
                return env
            Right ast -> case doOperation ast env of
                Left ss -> do
                    print ss
                    return env
                Right (asT, newEnv) -> print asT >> return newEnv

-- | Gère l'entrée utilisateur dans la boucle.
--
-- Cette fonction lit les lignes saisies par l'utilisateur, les traite et
-- met à jour l'environnement. La boucle se termine lorsque l'utilisateur
-- saisit "quit".
--
-- ==== Paramètres
-- - 'env' : L'environnement courant d'exécution.
manageInput :: Env -> IO ()
manageInput env = do
    putStr "Glados > " >> hFlush stdout
    line <- manageLines
    case line of
        "quit" -> putStr "\n"
        _ -> traitLine line env >>= manageInput
    hFlush stdout

-- | Fonction principale qui lance l'interpréteur LISP.
--
-- Initialise un environnement vide et démarre la boucle REPL.
interpreter :: IO ()
interpreter = do
    manageInput []