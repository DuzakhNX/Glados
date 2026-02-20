-- |
-- Module      : LISP.SExprToAst
-- Description : Conversion des S-Expressions en Abstract Syntax Tree (AST).
--
-- Ce module fournit des fonctions pour convertir des S-Expressions (SExpr)
-- en une représentation sous forme d'AST (Abstract Syntax Tree). 
-- L'AST est utilisé pour l'évaluation des expressions dans l'interpréteur LISP.

module LISP.SExprToAst (extractSymbol,
                        extractBinding,
                        extractClause,
                        sexprToAst) where

import LISP.DataType

-- | Extrait un symbole d'une S-Expression.
--
-- ==== Paramètres
-- - 'SExpr' : Une S-Expression qui doit contenir un symbole.
--
-- ==== Retour
-- Retourne le nom du symbole sous forme de chaîne, ou une erreur si l'entrée est invalide.
extractSymbol :: SExpr -> Either String String
extractSymbol (SSymbol arg) = Right arg
extractSymbol _ = Left "Bad parameter pass to the define keyword"

-- | Extrait une liaison variable-valeur d'une S-Expression 'let'.
--
-- ==== Paramètres
-- - 'SExpr' : Une S-Expression représentant une liaison (variable, valeur).
--
-- ==== Retour
-- Retourne une paire (nom de la variable, AST de la valeur), ou une erreur si l'entrée est invalide.
extractBinding :: SExpr -> Either String (String, Ast)
extractBinding (SList [SSymbol var, value]) = (,) var <$> sexprToAst value
extractBinding _ = Left "Bad parameter pass to the let keyword"

-- | Extrait une clause conditionnelle d'une S-Expression 'cond'.
--
-- ==== Paramètres
-- - 'SExpr' : Une clause de la forme '(condition résultat)'.
--
-- ==== Retour
-- Retourne une paire (AST de la condition, AST du résultat), ou une erreur si l'entrée est invalide.
extractClause :: SExpr -> Either String (Ast, Ast)
extractClause (SList [cond, result]) =
  (,) <$> sexprToAst cond <*> sexprToAst result
extractClause _ = Left "Bad parameter pass to cond"

-- | Convertit une S-Expression en AST.
--
-- Cette fonction gère la majorité des expressions LISP :
-- - Les entiers, booléens et symboles.
-- - Les structures de contrôle comme 'define', 'if', 'while' et 'for'.
-- - Les fonctions lambda et les appels de fonction.
-- - Les expressions bonus comme 'let', 'quote', 'and', 'or', 'try/catch', etc.
--
-- ==== Paramètres
-- - 'SExpr' : Une S-Expression à convertir.
--
-- ==== Retour
-- Retourne un AST valide ou une erreur sous forme de chaîne en cas d'entrée invalide.
--
-- ==== Exemples
--
-- >>> sexprToAst (SInt 42)
-- Right (Integer 42)
--
-- >>> sexprToAst (SList [SSymbol "define", SSymbol "x", SInt 5])
-- Right (Define (Symbol "x") (Integer 5))
sexprToAst :: SExpr -> Either String Ast
sexprToAst (SInt x) = Right $ Integer x
sexprToAst (SSymbol x) = Right $ Symbol x
sexprToAst (SBool x) = Right $ Boolean x

-- Définition de variables
sexprToAst (SList [SSymbol "define", SSymbol name, value]) = Define (Symbol name) <$> sexprToAst value
sexprToAst (SList [SSymbol "define", SList (SSymbol funcName : args), body]) =
  Define <$> (Call (Symbol funcName) <$> traverse sexprToAst args) <*> sexprToAst body
sexprToAst (SList [SSymbol "define", SInt _]) =
  Left "Invalid define statement: expected a symbol followed by an expression"

-- Boucle for
sexprToAst (SList [SSymbol "for", SSymbol var, start, end, body]) =
  For var <$> sexprToAst start <*> sexprToAst end <*> sexprToAst body

-- Boucle while
sexprToAst (SList [SSymbol "while", cond, body]) =
  While <$> sexprToAst cond <*> sexprToAst body

-- Instruction if
sexprToAst (SList [SSymbol "if", cond, thenBranch, elseBranch]) = do
  condAst <- sexprToAst cond
  thenAst <- sexprToAst thenBranch
  elseAst <- sexprToAst elseBranch
  return $ If condAst thenAst elseAst
sexprToAst (SList [SSymbol "if", _, _]) =
  Left "else branch missing"

sexprToAst (SList [SSymbol "if", _]) =
  Left "then and else branches missing"

sexprToAst (SList [SSymbol "if"]) =
  Left "condition, then, and else branches missing"

sexprToAst (SList (SSymbol "if" : _)) =
  Left "too many arguments"

-- Fonction lambda
sexprToAst (SList [SSymbol "lambda", SList args, body]) =
  Lambda <$> traverse extractSymbol args <*> sexprToAst body

sexprToAst (SList ((SList (SSymbol "lambda" : SList args : body)) : argsExpr)) = do
  lambdaAst <- sexprToAst (SList (SSymbol "lambda" : SList args : body))
  argsAst <- traverse sexprToAst argsExpr
  Right $ Call lambdaAst argsAst

-- let, quote, and, or et autres
sexprToAst (SList [SSymbol "let", SList bindings, body]) =
  Let <$> traverse extractBinding bindings <*> sexprToAst body
sexprToAst (SList [SSymbol "quote", expr]) = Right $ Quote expr
sexprToAst (SList (SSymbol "and" : args)) = And <$> traverse sexprToAst args
sexprToAst (SList (SSymbol "or" : args)) = Or <$> traverse sexprToAst args
sexprToAst (SList (SSymbol "cond" : clauses)) =
  Cond <$> traverse extractClause clauses <*> pure Nothing
sexprToAst (SList [SSymbol "defmacro", SSymbol name, SList args, body]) =
  Macro name <$> traverse extractSymbol args <*> sexprToAst body
sexprToAst (SList [SSymbol "module", SSymbol name, SList exports, body]) =
  Module name <$> traverse extractSymbol exports <*> sexprToAst body
sexprToAst (SList [SSymbol "import", SSymbol name]) = Right $ Import name
sexprToAst (SList [SSymbol "type?", expr, SSymbol typeName]) =
  TypeCheck <$> sexprToAst expr <*> Right typeName
sexprToAst (SList [SSymbol "try", body, SList [SSymbol "catch", handler]]) =
  Try <$> sexprToAst body <*> sexprToAst handler

-- Gestion des erreurs
sexprToAst (SList (SSymbol func : args)) = Call (Symbol func) <$> traverse sexprToAst args
sexprToAst (SList xs) = List <$> traverse sexprToAst xs
sexprToAst sexpr = Left $ "An error occur while parsing SExpr to Ast: " ++ show sexpr
