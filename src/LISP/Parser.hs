-- |
-- Module      : LISP.Parser
-- Description : Parseur des S-Expressions pour l'interpréteur LISP.
--
-- Ce module implémente le parseur pour les S-Expressions utilisées dans l'interpréteur LISP.
-- Il permet d'analyser des chaînes de caractères et de les convertir en expressions structurées.

module LISP.Parser 
    ( countParenthesis
    , concatTwoString
    , getInputLine
    , parseLine
    , manageLines
    , whitespace
    , removeSpaceBegin
    , removeSpaceEnd
    , removeSpaceBeginEnd
    , parseSInt
    , parseBool
    , parseSymbol
    , parseSList
    , parseCommand
    , parseSExpr'
    , parseSExpr
    , parseStringToSExpr
    ) where

import System.IO (isEOF)
import Text.Parsec (parse, try)
import Text.Parsec.String (Parser)
import Text.Parsec.Char (oneOf, char, digit, string')
import Text.Parsec.Combinator (many1, choice, optionMaybe)
import Control.Applicative ((<|>), many)
import Control.Monad (void)
import LISP.DataType (SExpr(..))

-- | Compte les parenthèses ouvrantes et fermantes dans une chaîne.
-- Retourne un compteur positif si les parenthèses sont déséquilibrées.
countParenthesis :: Int -> String -> Int
countParenthesis n [] = n
countParenthesis n ('(':xs) = countParenthesis (n + 1) xs
countParenthesis n (')':xs) = countParenthesis (n - 1) xs
countParenthesis n (_:xs) = countParenthesis n xs

-- | Concatène une chaîne avec une autre chaîne obtenue.
concatTwoString :: String -> IO String -> IO String
concatTwoString str ioStr = ioStr >>= (\sstr -> return (str ++ " " ++ sstr))

-- | Lit une ligne d'entrée utilisateur jusqu'à ce que toutes les parenthèses soient équilibrées.
getInputLine :: Int -> String -> IO String
getInputLine n line =
    if parenthesisNbr == 0
        then return line
        else concatTwoString line $ parseLine parenthesisNbr
    where parenthesisNbr = countParenthesis n line

-- | Parse une ligne complète en vérifiant les parenthèses.
parseLine :: Int -> IO String
parseLine n = do
    eof <- isEOF
    if eof
        then return "quit"
        else getLine >>= getInputLine n

-- | Gère la lecture de lignes multiples pour s'assurer que les parenthèses sont équilibrées.
manageLines :: IO String
manageLines = do
    parseLine 0

-- | Parseur pour les espaces blancs (espaces, tabulations, nouvelles lignes).
whitespace :: Parser ()
whitespace = void $ many $ oneOf " \n\t"

-- | Retire les espaces au début d'une chaîne avant d'appliquer un parseur.
removeSpaceBegin :: Parser a -> Parser a
removeSpaceBegin p = whitespace *> p

-- | Retire les espaces à la fin d'une chaîne après avoir appliqué un parseur.
removeSpaceEnd :: Parser a -> Parser a
removeSpaceEnd p = p <* whitespace

-- | Retire les espaces au début et à la fin d'une chaîne autour d'un parseur.
removeSpaceBeginEnd :: Parser a -> Parser a
removeSpaceBeginEnd p = whitespace *> p <* whitespace

-- | Parse un entier positif ou négatif et le transforme en 'SInt'.
parseSInt :: Parser SExpr
parseSInt = try $ do
    sign <- optionMaybe (char '-')
    n <- many1 digit
    case sign of
        Just '-' -> return $ SInt (negate $ read n)
        _        -> return $ SInt (read n)

-- | Parse une valeur booléenne : '#t' pour vrai, '#f' pour faux.
parseBool :: Parser SExpr
parseBool = do
    b <- removeSpaceBegin (string' "#t" <|> string' "#f")
    return $ SBool (b == "#t")

-- | Parse un symbole, composé de lettres, chiffres et caractères spéciaux valides.
parseSymbol :: Parser SExpr
parseSymbol = do
    n <- removeSpaceBegin $ many1 (oneOf (['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ "#+-*/?><%\\_="))
    return $ SSymbol n

-- | Parse une liste S-Expression entourée de parenthèses.
parseSList :: Parser SExpr
parseSList = do
    _ <- removeSpaceBeginEnd (char '(')
    exprs <- many (removeSpaceBeginEnd parseSExpr')
    _ <- removeSpaceBeginEnd (char ')')
    return $ SList exprs

-- | Parse une commande, représentée par un symbole suivi d'arguments.
parseCommand :: Parser SExpr
parseCommand = do
    cmd <- parseSymbol
    args <- many parseSExpr'
    if null args
        then return cmd
        else return $ SList (cmd : args)

-- | Parseur principal pour les sous-expressions.
parseSExpr' :: Parser SExpr
parseSExpr' = removeSpaceBeginEnd $ choice [parseSInt, parseBool, parseSymbol, parseSList]

-- | Parseur principal pour les S-Expressions.
parseSExpr :: Parser SExpr
parseSExpr = removeSpaceBeginEnd $ choice [parseSInt, parseBool, parseSList, parseCommand, parseSymbol]

-- | Parse une chaîne en une S-Expression.
-- Retourne une erreur sous forme de chaîne si le parsing échoue.
--
-- ==== Exemple
--
-- >>> parseStringToSExpr "42"
-- Right (SInt 42)
--
-- >>> parseStringToSExpr "(+ 1 2)"
-- Right (SList [SSymbol "+", SInt 1, SInt 2])
--
-- >>> parseStringToSExpr "(42"
-- Left "..."
parseStringToSExpr :: String -> Either String SExpr
parseStringToSExpr line = case parse parseSExpr "" line of
    Left err -> Left (show err)
    Right sexpr -> Right sexpr