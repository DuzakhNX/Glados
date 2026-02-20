-- |
-- Module      : LISP.Evaluation.Lambdas
-- Description : Évaluation des expressions dans l'interpréteur LISP.
--
-- Ce module implémente l'évaluation des expressions de type 'Ast' 
-- (Abstract Syntax Tree), notamment les boucles, les conditions, les fonctions 
-- lambda et les opérations logiques.

module LISP.Evaluation.Lambdas (doOperation) where

import LISP.DataType
import LISP.Evaluation.Builtins
import Control.Monad (foldM)

-- | Ajoute une nouvelle variable à l'environnement.
addToEnv :: String -> Ast -> Env -> Env
addToEnv name value env = (name, value) : env

-- | Étend l'environnement avec de nouvelles liaisons de variables.
extendEnv :: [String] -> [Ast] -> Env -> Env
extendEnv params args env = zip params args ++ env

-- | Évalue une condition 'if' et exécute la branche correspondante.
evalIf :: Ast -> Env -> Either String (Ast, Env)
evalIf (If cond thenExpr elseExpr) env = do
    condResult <- doOperation cond env
    case condResult of
        (Boolean True, newEnv)  -> doOperation thenExpr newEnv
        (Boolean False, newEnv) -> doOperation elseExpr newEnv
        _ -> Left "The condition in the if statement doesn't return a boolean."
evalIf _ _ = Left "An error occurred when evaluating the if statement."

-- | Évalue une boucle 'while' tant que la condition reste vraie.
evalWhile :: Ast -> Env -> Either String (Ast, Env)
evalWhile (While cond exec) env = do
    (condResult, newEnv) <- doOperation cond env
    case condResult of
        Boolean True  -> do
            (_, newEnvv) <- doOperation exec newEnv
            evalWhile (While cond exec) newEnvv
        Boolean False -> Right (None, env)
        _             -> Left "The condition in the while statement doesn't return a boolean."
evalWhile _ _ = Left "An error occurred when evaluating the while statement."

-- | Évalue une expression logique 'and' avec court-circuitage.
evalAnd :: [Ast] -> Env -> Either String (Ast, Env)
evalAnd [] env = Right (Boolean True, env)
evalAnd (expr:exprs) env = do
    (result, newEnv) <- doOperation expr env
    case result of
        Boolean False -> Right (Boolean False, newEnv)
        Boolean True  -> evalAnd exprs newEnv
        _             -> Left "Non-boolean value in And expression"

-- | Évalue une expression logique 'or' avec court-circuitage.
evalOr :: [Ast] -> Env -> Either String (Ast, Env)
evalOr [] env = Right (Boolean False, env)
evalOr (expr:exprs) env = do
    (result, newEnv) <- doOperation expr env
    case result of
        Boolean True  -> Right (Boolean True, newEnv)
        Boolean False -> evalOr exprs newEnv
        _             -> Left "Non-boolean value in Or expression"

-- | Évalue une expression AST en fonction de son type.
--
-- Cette fonction gère :
-- - Les valeurs entières, booléennes et symboles.
-- - Les conditions 'if'.
-- - Les boucles 'while'.
-- - Les définitions de variables et fonctions.
-- - Les appels de fonction, y compris les lambdas.
-- - Les opérations logiques 'and' et 'or'.
--
-- ==== Paramètres
-- - 'Ast' : L'expression AST à évaluer.
-- - 'Env' : L'environnement d'exécution.
--
-- ==== Retour
-- Retourne un tuple contenant l'AST évalué et le nouvel environnement.
doOperation :: Ast -> Env -> Either String (Ast, Env)
doOperation val@(Integer _) env = Right (val, env)
doOperation val@(Boolean _) env = Right (val, env)

-- Résolution des symboles.
doOperation (Symbol val) env = case lookup val env of
    Nothing -> Left $ "The symbol you're trying to get '" ++ val ++ "' doesn't exist"
    Just ast -> doOperation ast env

-- Évaluation des conditions 'if'.
doOperation (If cond thenExpr elseExpr) env = evalIf (If cond thenExpr elseExpr) env

-- Appel de fonctions.
doOperation (Call (Symbol func) args) env = do
    case lookup func env of
        Just (Lambda params body) -> do
            (evaluatedArgs, finalEnv) <- foldM evalArg ([], env) args
            let extendedEnv = extendEnv params evaluatedArgs finalEnv
            doOperation body extendedEnv
        _ -> do
            (evaluatedArgs, finalEnv) <- foldM evalArg ([], env) args
            case apply func evaluatedArgs of
                Left err -> Left err
                Right ast -> Right (ast, finalEnv)
    where
        evalArg (evaluated, currentEnv) arg = do
            (evaluatedArg, updatedEnv) <- doOperation arg currentEnv
            return (evaluated ++ [evaluatedArg], updatedEnv)

doOperation (Let bindings body) env = do
    evaluatedBindings <- mapM (\(name, value) -> do
        (evalValue, _) <- doOperation value env
        return (name, evalValue)) bindings
    let newEnv = foldr (\(name, value) acc -> addToEnv name value acc) env evaluatedBindings
    (result, _) <- doOperation body newEnv
    return (result, env)

doOperation (Begin []) env = Right (None, env)
doOperation (Begin [expr]) env = doOperation expr env 
doOperation (Begin (expr:rest)) env = do
    (_, updatedEnv) <- doOperation expr env
    doOperation (Begin rest) updatedEnv

doOperation (And expressions) env = do
    let evalAnd [] _ = Right (Boolean True, env)
        evalAnd (expr:rest) env = do
            (result, newEnv) <- doOperation expr env
            case result of
                Boolean False -> Right (Boolean False, newEnv)
                _ -> evalAnd rest newEnv
    evalAnd expressions env

-- doOperation (Call (Lambda params body) args) env = do
--     (evaluatedArgs, finalEnv) <- foldM evalArg ([], env) args
--     let extendedEnv = extendEnv params evaluatedArgs finalEnv
--     doOperation body extendedEnv
--     where
--         evalArg (evaluated, currentEnv) arg = do
--             (evaluatedArg, updatedEnv) <- doOperation arg currentEnv
--             return (evaluated ++ [evaluatedArg], updatedEnv)

-- Évaluation des boucles 'while'.
doOperation (While cond exec) env = evalWhile (While cond exec) env

-- Définition d'une variable.
doOperation (Define (Symbol name) value) env = case doOperation value env of
    Left err -> Left err
    Right (ast, _) -> Right (None, (name, ast):env)

doOperation (Define (Call (Symbol name) params) body) env = do
    let lambda = Lambda (map (\(Symbol s) -> s) params) body
        extendedEnv = addToEnv name lambda env
    Right (None, extendedEnv)

-- Définition d'une fonction lambda.
doOperation (Lambda params body) env = Right (Lambda params body, env)

-- Évaluation des expressions 'and'.
doOperation (And exprs) env = evalAnd exprs env

-- Évaluation des expressions 'or'.
doOperation (Or exprs) env = evalOr exprs env

-- Gestion par défaut pour les expressions non supportées.
doOperation _ _ = Left "We are not making this kind of evaluation here, oups!"