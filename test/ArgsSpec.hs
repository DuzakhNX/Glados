-- |
-- Module      : ArgsSpec
-- Description : Tests unitaires pour le module COMPILER.Args.
--
-- Ce module vérifie le comportement de `parseArgs` et d'autres fonctions du module `COMPILER.Args`.
-- Les tests valident la gestion des arguments de la ligne de commande, les cas d'erreur
-- et les comportements par défaut.
module ArgsSpec (spec) where

import Test.Hspec
import COMPILER.Args

-- | Tests unitaires pour `parseArgs`.
spec :: Spec
spec = do
  describe "parseArgs" $ do
    it "parses valid --lisp argument" $ do
      parseArgs ["--lisp"] `shouldBe` Right (Args Nothing Nothing (Just Lisp))

    it "parses valid --compilerToBC with input and output" $ do
      parseArgs ["--compilerToBC", "input.lisp", "-o", "output.bc"]
        `shouldBe` Right (Args (Just "input.lisp") (Just "output.bc") (Just CompilerToBC))

    it "throws an error for invalid option" $ do
      parseArgs ["--invalid"] `shouldBe` Left "Invalid option: --invalid"

    it "throws an error if no input file is provided" $ do
      parseArgs ["--compilerToInst"] `shouldBe` Left "No file to compile or execute selected."
