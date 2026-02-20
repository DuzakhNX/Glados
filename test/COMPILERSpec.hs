-- |
-- Module      : COMPILERSpec
-- Description : Tests pour les modules COMPILER.

module COMPILERSpec (spec) where

import Test.Hspec
import qualified AstToInstructionsSpec
import qualified ArgsSpec
import qualified WriteByteSpec
import qualified CompilerParserSpec
import qualified CompilerSExprToAstSpec

spec :: Spec
spec = do
    describe "AstToInstructions Tests" AstToInstructionsSpec.spec
    describe "Args Tests" ArgsSpec.spec
    describe "WriteByte Tests" WriteByteSpec.spec
    describe "Parser Tests" CompilerParserSpec.spec
    --describe "SExprToAst Tests" CompilerSExprToAstSpec.spec
