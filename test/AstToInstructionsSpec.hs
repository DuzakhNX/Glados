-- |
-- Module      : AstToInstructionsSpec
-- Description : Tests unitaires pour la conversion AST -> Instructions.
--
-- Ce module teste la transformation des AST en instructions.

module AstToInstructionsSpec where

import Test.Hspec
import COMPILER.AstToInstructions
import COMPILER.DataType

spec :: Spec
spec = do
  describe "astToInstruction" $ do
    it "converts a simple addition AST" $ do
      let ast = BinaryOp Add (Const (Integer 5)) (Const (Integer 3))
      let result = astToInstruction [ast] []
      result `shouldBe` [Push (Integer 3), Push (Integer 5), ADD]

    it "converts a while loop AST" $ do
      let cond = BinaryOp Lower (Symbol "x") (Const (Integer 10))
          body = [BinaryOp Add (Symbol "x") (Const (Integer 1))]
          ast = While cond body
      let result = astToInstruction [ast] []
      result `shouldSatisfy` (not . null)

    it "handles nested if statements" $ do
      let ast = IfBlock
                  (BinaryOp DoubleEq (Symbol "a") (Const (Integer 1)), [Return (Const (Integer 1))])
                  [(BinaryOp DoubleEq (Symbol "b") (Const (Integer 2)), [Return (Const (Integer 2))])]
                  (Just [Return (Const (Integer 0))])
      let result = astToInstruction [ast] []
      result `shouldSatisfy` (not . null)

