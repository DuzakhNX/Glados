-- |
-- Module      : ParserSpec
-- Description : Tests unitaires pour le parseur des S-Expressions.
--
-- Ce module teste la conversion des chaînes de caractères en S-Expressions
-- à l'aide du module 'LISP.Parser'.

module ParserSpec (spec) where

import Test.Hspec
import Text.Parsec (parse)
import LISP.Parser
import LISP.DataType (SExpr(..))

spec :: Spec
spec = do
  describe "countParenthesis" $ do
    it "Le nombre doit être correct, c'est à dire 0" $ do
      countParenthesis 0 "()" `shouldBe` 0
    it "Ici aussi le nombre de parenthèses doit être de 0, ensuite de -1 et de 3" $ do
      countParenthesis 0 "(())" `shouldBe` 0
      countParenthesis 0 "(()))" `shouldBe` -1
      countParenthesis 0 "(((" `shouldBe` 3
    it "Là, le nombre de parenthèses doit être normal sans tenir compte des non parenthèses" $ do
      countParenthesis 0 "(abc)" `shouldBe` 0
      countParenthesis 0 "a(b)c)" `shouldBe` -1

  describe "concatTwoString" $ do
    it "Concatenation d'un IO String et d'une String" $ do
      let ioStr = return "World"
      result <- concatTwoString "Hello" ioStr
      result `shouldBe` "Hello World"

  describe "getInputLine" $ do
    it "getInputLine utilisé avec une chaîne bien parenthèsée" $ do
      result <- getInputLine 0 "hello (world)"
      result `shouldBe` "hello (world)"

  describe "parseSInt" $ do
    it "Parse des nombre positifs" $ do
      parse parseSInt "" "123" `shouldBe` Right (SInt 123)
    it "Parse des nombre négatifs" $ do
      parse parseSInt "" "-456" `shouldBe` Right (SInt (-456))
    it "Parse des non nombre" $ do
      parse parseSInt "" "abc" `shouldSatisfy` isLeft

  describe "parseBool" $ do
    it "Parse du boolean true" $ do
      parse parseBool "" "#t" `shouldBe` Right (SBool True)
    it "Parse du boolean false" $ do
      parse parseBool "" "#f" `shouldBe` Right (SBool False)
    it "Parse d'un mauvais boolean true en syntaxe" $ do
      parse parseBool "" "true" `shouldSatisfy` isLeft

  describe "parseSymbol" $ do
    it "Parse d'un symbol" $ do
      parse parseSymbol "" "abc123" `shouldBe` Right (SSymbol "abc123")
      parse parseSymbol "" "+-*/" `shouldBe` Right (SSymbol "+-*/")
    it "Parse d'un symbol commençant comme une list en syntaxe" $ do
      parse parseSymbol "" "(symbol)" `shouldSatisfy` isLeft

  describe "parseSList" $ do
    it "Parse d'une liste d\'expressions" $ do
      parse parseSList "" "(1 2 3)" `shouldBe` Right (SList [SInt 1, SInt 2, SInt 3])
    it "Parse d'une liste de listes d\'expressions" $ do
      parse parseSList "" "((1) (2))" `shouldBe` Right (SList [SList [SInt 1], SList [SInt 2]])
    it "Parse d'une mauvaise liste d\'expression en syntaxe" $ do
      parse parseSList "" "(1 2" `shouldSatisfy` isLeft

  describe "parseCommand" $ do
    it "Parse d'une commande qui a deux arguments" $ do
      parse parseCommand "" "add 1 2" `shouldBe` Right (SList [SSymbol "add", SInt 1, SInt 2])
    it "Parse d'une commande qui n'a aucun argument" $ do
      parse parseCommand "" "quit" `shouldBe` Right (SSymbol "quit")
    it "Parse d'une mauvaise commande en syntaxe" $ do
      parse parseCommand "" "(command)" `shouldSatisfy` isLeft

  describe "parseStringToSExpr" $ do
    it "parses positive integer" $
      parseStringToSExpr "42" `shouldBe` Right (SInt 42)
    it "parses negative integer" $
      parseStringToSExpr "-42" `shouldBe` Right (SInt (-42))
    it "parses boolean true" $
      parseStringToSExpr "#t" `shouldBe` Right (SBool True)
    it "parses boolean false" $
      parseStringToSExpr "#f" `shouldBe` Right (SBool False)
    it "parses symbols" $
      parseStringToSExpr "foo" `shouldBe` Right (SSymbol "foo")
    it "parses symbols with special characters" $
      parseStringToSExpr "foo-bar" `shouldBe` Right (SSymbol "foo-bar")
    it "parses empty lists" $
      parseStringToSExpr "()" `shouldBe` Right (SList [])
    it "parses single-element lists" $
      parseStringToSExpr "(42)" `shouldBe` Right (SList [SInt 42])
    it "parses multi-element lists" $
      parseStringToSExpr "(1 2 3)" `shouldBe` Right (SList [SInt 1, SInt 2, SInt 3])
    it "parses nested lists" $
      parseStringToSExpr "((1) (2 3))" `shouldBe` Right (SList [SList [SInt 1], SList [SInt 2, SInt 3]])
    it "returns an error for unmatched parentheses" $
      parseStringToSExpr "(42" `shouldSatisfy` isLeft
  describe "parseCommand" $ do
    it "Parse d'une commande avec des arguments imbriqués" $ do
      parse parseCommand "" "add (sub 3 1) 2"
        `shouldBe` Right (SList [SSymbol "add", SList [SSymbol "sub", SInt 3, SInt 1], SInt 2])
    it "Parse une commande vide" $ do
      parse parseCommand "" "()" `shouldSatisfy` isLeft

  describe "parseSList" $ do
    it "Parse une liste avec des types mixtes" $ do
      parse parseSList "" "(1 #t abc123)"
        `shouldBe` Right (SList [SInt 1, SBool True, SSymbol "abc123"])
    it "Renvoie une erreur pour une liste avec des parenthèses déséquilibrées" $ do
      parse parseSList "" "(1 2"
        `shouldSatisfy` isLeft

  describe "parseStringToSExpr" $ do
    it "Parses une commande imbriquée" $ do
      parseStringToSExpr "(define (square x) (* x x))"
        `shouldBe` Right (SList [SSymbol "define", SList [SSymbol "square", SSymbol "x"], SList [SSymbol "*", SSymbol "x", SSymbol "x"]])
    it "Renvoie une erreur pour des caractères non supportés" $ do
      parseStringToSExpr "(define @x 5)"
        `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft _        = False
