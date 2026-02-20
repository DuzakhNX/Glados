-- |
-- Module      : BuiltinsSpec
-- Description : Tests unitaires pour les builtins dans l'interpréteur LISP.
--
-- Ce module teste les fonctions arithmétiques et comparatives 
-- implémentées dans 'LISP.Evaluation.Builtins'.

module BuiltinsSpec where

import Test.Hspec
import LISP.Evaluation.Builtins
import LISP.DataType

spec :: Spec
spec = do
  describe "apply" $ do
    it "test addition" $
      apply "+" [Integer 2, Integer 3] `shouldBe` Right (Integer 5)
    it "test subtraction" $
      apply "-" [Integer 5, Integer 3] `shouldBe` Right (Integer 2)
    it "test multiplication" $
      apply "*" [Integer 4, Integer 3] `shouldBe` Right (Integer 12)
    it "division by zero" $
      apply "div" [Integer 10, Integer 0] `shouldBe` Left "Bad division"
    it "mod with positive integers" $
      apply "mod" [Integer 10, Integer 3] `shouldBe` Right (Integer 1)
    it "mod with zero divisor" $
      apply "mod" [Integer 10, Integer 0] `shouldBe` Left "Bad modulo"
    it "mod with negative dividend" $
      apply "mod" [Integer (-10), Integer 3] `shouldBe` Right (Integer 2)
    it "returns an error for unknown functions" $
      apply "unknown" [Integer 1, Integer 2] `shouldSatisfy` isLeft
    it "test equality" $
      apply "eq?" [Integer 4, Integer 4] `shouldBe` Right (Boolean True)
    it "test <" $
      apply "<" [Integer 2, Integer 3] `shouldBe` Right (Boolean True)
    it "test greater-than comparison" $
      apply ">" [Integer 10, Integer 5] `shouldBe` Right (Boolean True)
    it "test less-than-or-equal comparison" $
      apply "<=" [Integer 5, Integer 5] `shouldBe` Right (Boolean True)
    it "first element of a list" $
      apply "head" [List [Integer 1, Integer 2, Integer 3]] `shouldBe` Right (Integer 1)
    it "called on an empty list" $
      apply "head" [List []] `shouldBe` Left "Error: head called on an empty list"
    it "called with a non list argument" $
      apply "head" [Integer 1] `shouldBe` Left "Error: head expects a list argument"

  where
    isLeft (Left _) = True
    isLeft _        = False