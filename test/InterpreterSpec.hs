-- |
-- Module      : InterpreterSpec
-- Description : Tests pour l'interpréteur principal.

module InterpreterSpec where

import Test.Hspec
import LISP.Interpreter (interpreter, traitLine)
import LISP.DataType

spec :: Spec
spec = do
  describe "traitLine" $ do
    it "handles invalid input gracefully" $ do
      let env = []
      result <- traitLine "(+ 1 )" env
      result `shouldBe` env