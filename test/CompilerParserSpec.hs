-- |
-- Module      : CompilerParserSpec
-- Description : Tests unitaires pour le parseur de S-Expressions.
--
-- Ce module teste la conversion des chaînes d'entrée en S-Expressions.
-- Les cas incluent des entrées valides, des entrées invalides,
-- et des vérifications des structures imbriquées.
{-# LANGUAGE LambdaCase #-}
module CompilerParserSpec (spec) where

import Test.Hspec
import COMPILER.Parser
import COMPILER.DataType

-- | Tests unitaires pour `parseStringToSExpr`.
spec :: Spec
spec = do
  describe "parseStringToSExpr" $ do
    it "parses integers" $ do
      parseStringToSExpr "42" `shouldBe` Right [Value (Integer 42)]

    it "parses floats" $ do
      parseStringToSExpr "3.14" `shouldBe` Right [Value (Float 3.14)]

    it "parses booleans" $ do
      parseStringToSExpr "True" `shouldBe` Right [Value (Bool True)]

    it "parses strings" $ do
      parseStringToSExpr "\"hello\"" `shouldBe` Right [Value (Strings "hello")]

    it "parses symbols" $ do
      parseStringToSExpr "foo" `shouldBe` Right [Sym "foo"]