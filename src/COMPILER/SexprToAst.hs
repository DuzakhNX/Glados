{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE FlexibleInstances #-}

-- |
-- Module      : COMPILER.SexprToAst
-- Description : Conversion des S-Expressions en Abstract Syntax Tree (AST).
--
-- Ce module fournit des fonctions pour convertir des S-Expressions (SExpr)
-- en une représentation sous forme d'AST (Abstract Syntax Tree).
-- L'AST est ensuite utilisé pour la compilation ou l'évaluation dans d'autres
-- parties du compilateur.
--
-- ==== Fonctionnalités principales
-- - Transformation des S-Expressions en AST.
-- - Vérification de la validité des structures comme les fonctions, les boucles, etc.
-- - Gestion des erreurs pour les S-Expressions mal formées.
module COMPILER.SexprToAst ( sexprToAst, finalSExprToAst ) where

import Control.Applicative ((<|>), Alternative, empty, many)
import Data.List (findIndex)
import COMPILER.DataType

data ParserError = ParserError Int String deriving (Show)

newtype Parser a = Parser { runParser :: [SExpr] -> Either ParserError (a, [SExpr]) }

instance Functor Parser where
  fmap f (Parser p) = Parser $ \sexpr -> do
      (x, sexpr') <- p sexpr
      return (f x, sexpr')

instance Applicative Parser where
  pure x = Parser $ \sexpr -> Right (x, sexpr)
  (Parser p1) <*> (Parser p2) = Parser $ \sexpr -> do
      (f, sexpr') <- p1 sexpr
      (a, sexpr'') <- p2 sexpr'
      return (f a, sexpr'')

instance Alternative (Either ParserError) where
  empty = Left $ ParserError 0 "empty"
  Left _ <|> e2 = e2
  e1 <|> _ = e1

instance Alternative Parser where
  empty = Parser $ const empty
  (Parser p1) <|> (Parser p2) =
    Parser $ \input -> p1 input <|> p2 input

justIndex :: (a -> Bool) -> [a] -> Int
justIndex predicate list = case findIndex predicate list of
    Just index -> index
    Prelude.Nothing -> error "Element not found"

between :: Parser a -> Parser b -> Parser c -> Parser c
between a b c = getMiddle <$> a <*> c <*> b
    where
        getMiddle _ x _ = x

parseSExpr :: SExpr -> Parser SExpr
parseSExpr sexpr = Parser $ \case
    (x:xs)
      | x == sexpr -> Right (sexpr, xs)
    _      -> Left (ParserError 0 "Nothing to parse here")

parseValue :: SExpr -> Parser Ast
parseValue (Value (Integer _)) = Parser $ \case
    (Value (Integer x):xs) -> Right (Const (Integer x), xs)
    _ -> Left (ParserError 0 "Impossible to parse the value Integer")
parseValue (Value (Float _)) = Parser $ \case
    (Value (Float x):xs) -> Right (Const (Float x), xs)
    _ -> Left (ParserError 0 "Impossible to parse the value Float")
parseValue (Value (Char _)) = Parser $ \case
    (Value (Char x):xs) -> Right (Const (Char x), xs)
    _ -> Left (ParserError 0 "Impossible to parse the value Char")
parseValue (Sym _) = Parser $ \case
    (Sym x:xs) -> Right (Symbol x, xs)
    _          -> Left (ParserError 0 "Impossible to parse the value Sym")
parseValue (Value (Strings _)) = Parser $ \case
    (Value (Strings x):xs) -> Right (Const (Strings x), xs)
    _ -> Left (ParserError 0 "Impossible to parse the value Strings")
parseValue _ = empty

parseInteger :: Parser Ast
parseInteger = parseValue (Value (Integer 0))

parseFloat :: Parser Ast
parseFloat = parseValue (Value (Float 0))

parseCharAst :: Parser Ast
parseCharAst = parseValue (Value (Char '_'))

parseStringAst :: Parser Ast
parseStringAst = parseValue (Value (Strings ""))

parseSymbol :: Parser Ast
parseSymbol = parseValue (Sym "")

parseBoolean :: Parser Ast
parseBoolean = Const (Bool True) <$ parseSExpr (Value (Bool True))
           <|> Const (Bool False) <$ parseSExpr (Value (Bool False))

parseNil :: Parser Ast
parseNil = Const Nil <$ parseSExpr (Value Nil)

possibleParser :: [(String, Parser Ast)]
possibleParser = [ ("equalParser", parseEqual)
                    , ("ternaryParser", parseTernary)
                    , ("andOrParser", parseAndOr)
                    , ("notParser", parseNot)
                    , ("compParser", parseComparisons)
                    , ("arithParser", parseOpBin)
                    , ("functionParser", parseFunction)
                    , ("returnParser", parseReturn)
                    , ("indexParser", parsePosition)
                    , ("constParser", parseConst)
                    , ("symbolParser", parseSymbol)
                    , ("nestedParser", parseElemBtwParenthesis)]

parseElemOfList :: Parser Ast
parseElemOfList = foldr ((<|>) . snd) empty possibleParser

selectFromThis :: String -> Parser Ast
selectFromThis "" = parseElemOfList
selectFromThis str = foldr ((<|>) . snd) empty selected
    where
        selected = drop (justIndex (\x -> fst x == str) possibleParser) possibleParser

selectAfterThis :: String -> Parser Ast
selectAfterThis "" = parseElemOfList
selectAfterThis str = foldr ((<|>) . snd) empty selected
    where
        selected = drop (justIndex (\x -> fst x == str) possibleParser + 1) possibleParser

parseBinary :: String -> Parser OpBin -> Parser Ast
parseBinary string p = applyBin <$> parseStartingAtIndexPlus <*> p <*> parseStartingAtIndex
    where
        parseStartingAtIndex = selectFromThis string
        parseStartingAtIndexPlus = selectAfterThis string
        applyBin x op y = BinaryOp op x y

parseEqual :: Parser Ast
parseEqual = parseBinary "equalParser" (Equal <$ parseSExpr (Binary Equal))

parseTernary :: Parser Ast
parseTernary = applyTernary <$> selectAfterThis "ternaryParser" <*> parseSExpr QuestionMark <*> parseElemOfList <*> parseSExpr Colon <*> parseElemOfList
    where
        applyTernary bool _ true _ = TernOp Ternary bool true

parseAndOr :: Parser Ast
parseAndOr = parseBinary "andOrParser" (BoolAnd <$ parseSExpr (Binary BoolAnd) <|> BoolOr <$ parseSExpr (Binary BoolOr))

parseUn :: String -> Parser UnOp -> Parser Ast
parseUn name p = UnaOp <$> p <*> selectAfterThis name

parseNot :: Parser Ast
parseNot = parseUn "notParser" (BoolNot <$ parseSExpr (Unary BoolNot))

parseComparisons :: Parser Ast
parseComparisons = parseBinary "compParser" (DoubleEq <$ parseSExpr (Binary DoubleEq)
                                         <|> LowerEq <$ parseSExpr (Binary LowerEq)
                                         <|> Lower <$ parseSExpr (Binary Lower)
                                         <|> GreaterEq <$ parseSExpr (Binary GreaterEq)
                                         <|> Greater <$ parseSExpr (Binary Greater)
                                         <|> NotEq <$ parseSExpr (Binary NotEq))

parseOpBin :: Parser Ast
parseOpBin = parseBinary "arithParser" pars
    where
        pars = Add <$ parseSExpr (Binary Add)
           <|> Sub <$ parseSExpr (Binary Sub)
           <|> Mul <$ parseSExpr (Binary Mul)
           <|> Div <$ parseSExpr (Binary Div)
           <|> Mod <$ parseSExpr (Binary Mod)

parseSymbolString :: Parser String
parseSymbolString = symToString <$> parseSymbol
    where
        symToString (Symbol x) = x
        symToString _ = undefined

parseFunction :: Parser Ast
parseFunction = Function <$> parseSymbolString <*> between (parseSExpr OpenParenthesis) (parseSExpr CloseParenthesis) (parseElemBtwSquareParenthesis parseElemOfList)

parseReturn :: Parser Ast
parseReturn = applyReturn <$> parseSExpr (Sym "return") <*> (parseElemOfList <|> pure (Const Nil))
    where
        applyReturn _ = Return

parsePosition :: Parser Ast
parsePosition = applyPos <$> parseSymbol <*> between (parseSExpr OpenSquare) (parseSExpr CloseSquare) parseElemOfList
    where
        applyPos (Symbol var) index = IndexOf var index
        applyPos _ _ = None

parseElemOfStatement :: Parser [(Ast, Ast)]
parseElemOfStatement = combin <$> parseStatementContent <*> many parseNextElem <|> pure []
    where
        betwenColon i1 _ i2 = (i1, i2)
        parseStatementContent = betwenColon <$> parseElemOfList <*> parseSExpr Colon <*> parseElemOfList
        parseNextElem = second <$> parseSExpr Comma <*> parseStatementContent
        combin :: a -> [a] -> [a]
        combin x xs = x:xs
        second :: a -> b -> b
        second _ b = b

parseStatement :: Parser Ast
parseStatement = Dict <$> between (parseSExpr OpenCurly) (parseSExpr CloseCurly) parseElemOfStatement

parseElemBtwParenthesis :: Parser Ast
parseElemBtwParenthesis = between (parseSExpr OpenParenthesis) (parseSExpr CloseParenthesis) parseElemOfList

parseElemBtwSquareParenthesis :: Parser a -> Parser [a]
parseElemBtwSquareParenthesis p = combin <$> p <*> many parseNextElem <|> pure []
    where
        parseNextElem = second <$> parseSExpr Comma <*> p
        combin :: a -> [a] -> [a]
        combin x xs = x:xs
        second :: a -> b -> b
        second _ b = b

parseList :: Parser Ast
parseList = List <$> between (parseSExpr OpenSquare) (parseSExpr CloseSquare) (parseElemBtwSquareParenthesis parseElemOfList)

parseConst :: Parser Ast
parseConst = parseFloat
         <|> parseInteger
         <|> parseList
         <|> parseBoolean
         <|> parseCharAst
         <|> parseStringAst
         <|> parseNil
         <|> parseStatement

parseBlock :: Parser [Ast]
parseBlock = between (parseSExpr OpenCurly) (parseSExpr CloseCurly) (many parseAst)

parseElseIf :: Parser [(Ast, [Ast])]
parseElseIf = many (applyElseIf <$> parseSExpr (Sym "else-if") <*> parseElemBtwParenthesis <*> parseBlock)
    where
        applyElseIf _ params block = (params, block)

parseElse :: Parser (Maybe [Ast])
parseElse = fmap Just (second <$> parseSExpr (Sym "else") <*> parseBlock) <|> pure Prelude.Nothing
    where
        second :: a -> b -> b
        second _ b = b

parseIf :: Parser Ast
parseIf = IfBlock <$> (applyIf <$> parseSExpr (Sym "if") <*> parseElemBtwParenthesis <*> parseBlock) <*> parseElseIf <*> parseElse
    where
        applyIf _ cond block = (cond, block)

parseWhile :: Parser Ast
parseWhile = While <$ parseSExpr (Sym "while") <*> parseElemBtwParenthesis <*> parseBlock

parseFor :: Parser Ast
parseFor = applyFor <$> parseSExpr (Sym "for") <*> loop <*> parseBlock
    where
        applyFor _ (ini, cond, inc) = For ini cond inc
        loop = between (parseSExpr OpenParenthesis) (parseSExpr CloseParenthesis) (cond <$> elemOfList <*> parseSExpr SemiColon <*> elemOfList <*> parseSExpr SemiColon <*> elemOfList)
        cond a _ b _ c = (a, b, c)
        elemOfList = parseElemOfList <|> pure None

parseFunctionDef :: Parser Ast
parseFunctionDef = applyDef <$> parseSExpr (Sym "def") <*> parseSymbolString <*> between (parseSExpr OpenParenthesis) (parseSExpr CloseParenthesis) (parseElemBtwSquareParenthesis parseSymbolString) <*> parseBlock
    where
        applyDef _ = FunctionDefine

parseAst :: Parser Ast
parseAst = (extractFirst <$> (parseElemOfList <|> pure None) <*> parseSExpr SemiColon)
        <|> parseIf
        <|> parseWhile
        <|> parseFor
        <|> parseFunctionDef
    where
        extractFirst x _ = x

sexprToAst :: [SExpr] -> Either String [Ast]
sexprToAst [] = Right []
sexprToAst sexprs = case runParser parseAst sexprs of
                        Right (x, xs) -> case sexprToAst xs of
                            Right xs' -> Right (x:xs')
                            Left err -> Left err
                        Left (ParserError _ err') -> Left err'

verifyAttribute :: [Ast] -> Maybe String
verifyAttribute [] = Prelude.Nothing
verifyAttribute ((BinaryOp Equal (Symbol _) _) : xs) = verifyAttribute xs
verifyAttribute ((BinaryOp Equal (IndexOf _ _) _) : xs) = verifyAttribute xs
verifyAttribute ((BinaryOp Equal _ _) : xs) = Just "Error: you're not allow to assign to something other than symbol or list, stupid"
verifyAttribute ((Return _) : xs) = Just "Error: You're doing a return outside a function, stupid"
verifyAttribute ((FunctionDefine _ _ block) : xs) = case verifyFunctionDefine block of
    Prelude.Nothing -> verifyAttribute xs
    Just err -> Just err
    where
        verifyFunctionDefine [] = Prelude.Nothing
        verifyFunctionDefine ((BinaryOp Equal (Symbol _) _) : xs) = verifyFunctionDefine xs
        verifyFunctionDefine ((BinaryOp Equal (IndexOf _ _) _) : xs) = verifyFunctionDefine xs
        verifyFunctionDefine ((BinaryOp Equal _ _) : xs) = Just "Error: you're not allow to assign to something other than symbol or list, stupid"
        verifyFunctionDefine ((FunctionDefine _ _ block) : xs) = Just "Error: you're not allow to declare a function inside a function, stupid"
        verifyFunctionDefine (_:xs) = verifyFunctionDefine xs
verifyAttribute (_:xs) = verifyAttribute xs

defineAgain :: [Ast] -> [String] -> Maybe String
defineAgain [] _ = Prelude.Nothing
defineAgain ((FunctionDefine name _ _) : xs) names = if name `elem` names
    then Just ("Error: you're trying to redefine function " ++ name)
    else defineAgain xs (name : names)
defineAgain (_:xs) names = defineAgain xs names

checkMain :: [Ast] -> [String] -> Maybe String
checkMain [] names = if "main" `elem` names
    then Prelude.Nothing
    else Just ("Error: there is no main function in there")
checkMain ((FunctionDefine name _ _) : xs) names = checkMain xs (name : names)
checkMain (_:xs) names = checkMain xs names

checkNotFunction :: [Ast] -> [Ast] -> Maybe String
checkNotFunction [] [] = Prelude.Nothing
checkNotFunction [] _ = Just "Error: something is outside a function"
checkNotFunction (x@(FunctionDefine name _ _):xs) y = checkNotFunction xs y
checkNotFunction (x:xs) y = checkNotFunction xs (x:y)

finalSExprToAst :: [Ast] -> Either String [Ast]
finalSExprToAst ast = case verifyAttribute ast of
    Prelude.Nothing -> case defineAgain ast [] of
        Prelude.Nothing -> case checkMain ast [] of
            Prelude.Nothing -> case checkNotFunction ast [] of
                Prelude.Nothing -> Right ast
                Just err''' -> Left err'''
            Just err'' -> Left err''
        Just err' -> Left err'
    Just err -> Left err
