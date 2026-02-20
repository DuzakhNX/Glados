-- |
-- Module      : Spec
-- Description : Point d'entrée principal pour l'exécution des tests unitaires.
--
-- Ce module regroupe tous les tests unitaires des différents composants.

module Main (main) where

import Test.Hspec
import qualified LISPSpec
import qualified COMPILERSpec

-- | Point d'entrée principal pour exécuter toutes les suites de tests.
main :: IO ()
main = hspec $ do
    describe "LISP Tests" LISPSpec.spec
    describe "COMPILER Tests" COMPILERSpec.spec
