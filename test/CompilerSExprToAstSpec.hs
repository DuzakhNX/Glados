-- |
-- Module      : CompilerSExprToAstSpec
-- Description : Tests unitaires pour la conversion des S-Expressions en AST.
--
-- Ce module vérifie la conversion correcte des S-Expressions en Abstract Syntax Tree (AST),
-- ainsi que la gestion des erreurs pour les entrées mal formées.
module CompilerSExprToAstSpec (spec) where

import Test.Hspec
import COMPILER.SexprToAst
import COMPILER.DataType

-- | Tests unitaires pour `sexprToAst`.
spec :: Spec
spec = do
  describe "sexprToAst" $ do
    it "converts integers to AST" $ do
      sexprToAst [Value (Integer 42)] `shouldBe` Right [Const (Integer 42)]

    it "converts symbols to AST" $ do
      sexprToAst [Sym "foo"] `shouldBe` Right [Symbol "foo"]

    it "converts booleans to AST" $ do
      sexprToAst [Value (Bool True)] `shouldBe` Right [Const (Bool True)]

    it "returns an error for invalid S-Expressions" $ do
      sexprToAst [OpenParenthesis] `shouldBe` Left "An error occur while parsing SExpr to Ast: OpenParenthesis"
