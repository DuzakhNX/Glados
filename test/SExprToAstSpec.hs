-- |
-- Module      : SExprToAstSpec
-- Description : Tests unitaires pour la conversion des S-Expressions en AST.
--
-- Ce module teste la transformation des S-Expressions en Abstract Syntax Tree (AST)
-- réalisée par le module 'LISP.SExprToAst'.

module SExprToAstSpec where

import Test.Hspec
import LISP.SExprToAst
import LISP.DataType

spec :: Spec
spec = do
  describe "extractSymbol" $ do
    it "Utilisation de SSymbol" $ do
      extractSymbol (SSymbol "test") `shouldBe` Right "test"
    it "Utilisation d'une SExpr autre que SSymbol" $ do
      extractSymbol (SInt 42) `shouldBe` Left "Bad parameter pass to the define keyword"

  describe "extractBinding" $ do
    it "Utilisation d'un symbol et d'un SExpr aléatoire pour simuler un let" $ do
      let sexpr = SList [SSymbol "x", SInt 42]
      extractBinding sexpr `shouldBe` Right ("x", Integer 42)
    it "Utilisation d'une mauvaise syntaxe pour le let" $ do
      let sexpr = SList [SInt 1, SInt 2]
      extractBinding sexpr `shouldBe` Left "Bad parameter pass to the let keyword"

  describe "sexprToAst" $ do
    it "converts integers" $
      sexprToAst (SInt 42) `shouldBe` Right (Integer 42)
    it "converts symbols" $
      sexprToAst (SSymbol "foo") `shouldBe` Right (Symbol "foo")
    it "converts boolean" $ do
      sexprToAst (SBool True) `shouldBe` Right (Boolean True)
    it "parses simple define" $
      sexprToAst (SList [SSymbol "define", SSymbol "x", SInt 42])
        `shouldBe` Right (Define (Symbol "x") (Integer 42))
    it "returns an error for invalid define" $
      sexprToAst (SList [SSymbol "define", SInt 42]) `shouldSatisfy` isLeft
    it "parses if expressions" $
      sexprToAst (SList [SSymbol "if", SBool True, SInt 1, SInt 0])
      `shouldBe` Right (If (Boolean True) (Integer 1) (Integer 0))
    it "parses while loops" $
      sexprToAst (SList [SSymbol "while", SBool True, SInt 1])
      `shouldBe` Right (While (Boolean True) (Integer 1))
    it "parses let expressions" $
      sexprToAst (SList [SSymbol "let", SList [SList [SSymbol "x", SInt 42]], SSymbol "x"])
      `shouldBe` Right (Let [("x", Integer 42)] (Symbol "x"))
    it "Call d'une fonction" $ do
      sexprToAst (SList [SSymbol "add", SInt 1, SInt 2])
      `shouldBe` Right (Call (Symbol "add") [Integer 1, Integer 2])
    it "Mauvais paramètre passé à define" $ do
      sexprToAst (SList [SSymbol "define", SInt 1])
      `shouldBe` Left "Invalid define statement: expected a symbol followed by an expression"
    it "Pas assez de blocs passé à if" $ do
      sexprToAst (SList [SSymbol "if", SBool True, SInt 1])
      `shouldBe` Left "else branch missing"
  describe "sexprToAst" $ do
    it "parses complex define with nested expressions" $ do
      let sexpr = SList [SSymbol "define", SSymbol "x", SList [SSymbol "+", SInt 1, SInt 2]]
      sexprToAst sexpr `shouldBe` Right (Define (Symbol "x") (Call (Symbol "+") [Integer 1, Integer 2]))
    it "parses nested let bindings" $ do
      let sexpr = SList [SSymbol "let",
                         SList [SList [SSymbol "x", SInt 10],
                                SList [SSymbol "y", SList [SSymbol "+", SSymbol "x", SInt 1]]],
                         SList [SSymbol "+", SSymbol "x", SSymbol "y"]]
      sexprToAst sexpr `shouldBe` Right (Let [("x", Integer 10), ("y", Call (Symbol "+") [Symbol "x", Integer 1])] (Call (Symbol "+") [Symbol "x", Symbol "y"]))
    it "handles invalid nested let bindings" $ do
      let invalid = SList [SSymbol "let", SList [SList [SSymbol "x"]], SInt 10]
      sexprToAst invalid `shouldBe` Left "Bad parameter pass to the let keyword"
    it "parses function calls with multiple arguments" $ do
      let sexpr = SList [SSymbol "add", SInt 1, SInt 2, SInt 3]
      sexprToAst sexpr `shouldBe` Right (Call (Symbol "add") [Integer 1, Integer 2, Integer 3])
  where
    isLeft (Left _) = True
    isLeft _        = False