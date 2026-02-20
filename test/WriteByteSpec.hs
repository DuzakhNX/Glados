-- |
-- Module      : WriteByteSpec
-- Description : Tests unitaires pour le module COMPILER.WriteByte.
--
-- Ce module vérifie la lecture et l'écriture des instructions en bytecode.
-- Les tests valident la sérialisation et la désérialisation correctes
-- des instructions, ainsi que la gestion des fichiers.
module WriteByteSpec (spec) where

import Test.Hspec
import COMPILER.WriteByte
import COMPILER.DataType (Instruction(..), Type(..))
import System.IO.Error (catchIOError)

-- | Tests unitaires pour les fonctions `writeBinaryInstructions` et `readBinaryInstructions`.
spec :: Spec
spec = do
  describe "writeBinaryInstructions and readBinaryInstructions" $ do
    it "writes and reads binary instructions without error" $ do
        let instructions = [ADD, SUB, MUL]
        writeBinaryInstructions instructions "tempFile"
        result <- readBinaryInstructions "tempFile"
        result `shouldBe` instructions
        putStrLn "Test passed without removing the file."