-- |
-- Module      : LISPSpec
-- Description : Tests pour les modules LISP.

module LISPSpec (spec) where

import Test.Hspec
import qualified BuiltinsSpec
import qualified LambdasSpec
import qualified ParserSpec
import qualified SExprToAstSpec
import qualified InterpreterSpec

spec :: Spec
spec = do
    describe "Builtins Tests" BuiltinsSpec.spec
    describe "Lambdas Tests" LambdasSpec.spec
    describe "Parser Tests" ParserSpec.spec
    describe "SExprToAst Tests" SExprToAstSpec.spec
    describe "Interpreter Tests" InterpreterSpec.spec
