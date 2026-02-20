-- |
-- Module      : LambdasSpec
-- Description : Tests unitaires pour l'évaluation des lambdas et des expressions complexes.
--
-- Ce module teste l'évaluation des expressions lambda, des boucles et des conditions 
-- dans le module 'LISP.Evaluation.Lambdas'.

module LambdasSpec (spec) where

import Test.Hspec
import LISP.Evaluation.Lambdas
import LISP.DataType

spec :: Spec
spec = do
  describe "doOperation" $ do
    it "evaluates integer" $ do
      let env = []
      doOperation (Integer 42) env `shouldBe` Right (Integer 42, env)
    it "evaluates boolean" $ do
      let env = []
      doOperation (Boolean True) env `shouldBe` Right (Boolean True, env)
    it "evaluates symbols" $ do
      let env = [("x", Integer 42)]
      doOperation (Symbol "x") env `shouldBe` Right (Integer 42, env)
    it "returns an error for undefined symbols" $ do
      let env = []
      doOperation (Symbol "x") env `shouldBe` Left "The symbol you're trying to get 'x' doesn't exist"
    it "evaluates if statement" $ do
      let env = []
      doOperation (If (Boolean True) (Integer 1) (Integer 0)) env `shouldBe` Right (Integer 1, env)
      doOperation (If (Boolean False) (Integer 1) (Integer 0)) env `shouldBe` Right (Integer 0, env)
      doOperation (If (Integer 5) (Integer 1) (Integer 0)) env
        `shouldBe` Left "The condition in the if statement doesn't return a boolean."
    it "evaluates while loops" $ do
      let env = [("i", Integer 0)]
          cond = Call (Symbol "<") [Symbol "i", Integer 5]
          body = Define (Symbol "i") (Call (Symbol "+") [Symbol "i", Integer 1])
      doOperation (While cond body) env
      `shouldBe` Right (None, [("i", Integer 5),("i", Integer 4),("i", Integer 3),("i", Integer 2),("i", Integer 1),("i", Integer 0)])
    it "evaluates And" $ do
      let env = []
      doOperation (And [Boolean True, Boolean True]) env `shouldBe` Right (Boolean True, env)
      doOperation (And [Boolean True, Boolean False]) env `shouldBe` Right (Boolean False, env)
    it "evaluates Or" $ do
      let env = []
      doOperation (Or [Boolean False, Boolean True]) env `shouldBe` Right (Boolean True, env)
      doOperation (Or [Boolean False, Boolean False]) env `shouldBe` Right (Boolean False, env)
      doOperation (Or [Boolean False, Integer 1]) env `shouldBe` Left "Non-boolean value in Or expression"
    it "evaluates Call with Lambdas" $ do
      let env = [("add", Lambda ["x", "y"] (Call (Symbol "+") [Symbol "x", Symbol "y"]))]
          args = [Integer 2, Integer 3]
      doOperation (Call (Symbol "add") args) env `shouldBe` Right (Integer 5, [("x", Integer 2), ("y", Integer 3), ("add", Lambda ["x", "y"] (Call (Symbol "+") [Symbol "x", Symbol "y"]))])
    it "evaluates let bindings" $ do
      let env = []
      let bindings = [("x", Integer 10), ("y", Integer 20)]
          body = Call (Symbol "+") [Symbol "x", Symbol "y"]
      doOperation (Let bindings body) env `shouldBe` Right (Integer 30, env)
    it "evaluates Define" $ do
      let env = []
      doOperation (Define (Symbol "x") (Integer 42)) env `shouldBe` Right (None, [("x", Integer 42)])
    it "evaluates Define for functions" $ do
      let env = []
          func = Define (Call (Symbol "add") [Symbol "a", Symbol "b"]) (Call (Symbol "+") [Symbol "a", Symbol "b"])
      doOperation func env `shouldBe` Right (None, [("add", Lambda ["a", "b"] (Call (Symbol "+") [Symbol "a", Symbol "b"]))])
    it "evaluates error" $ do
      doOperation None [] `shouldBe` Left "We are not making this kind of evaluation here, oups!"
