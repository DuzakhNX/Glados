-- |
-- Module      : COMPILER.Parser
-- Description : Analyseur syntaxique pour convertir le code source en S-Expressions.
--
-- Ce module implémente un parseur capable de transformer une chaîne de caractères
-- représentant un programme en S-Expressions (SExpr). Ces S-Expressions sont
-- ensuite utilisées pour générer des AST (Abstract Syntax Tree) dans d'autres
-- parties du compilateur.
--
-- ==== Fonctionnalités principales
-- - Analyse lexicale et syntaxique du code source.
-- - Conversion des éléments comme les nombres, booléens, symboles, listes, etc.
-- - Gestion des structures complexes comme les parenthèses et les commandes imbriquées.
module COMPILER.Parser (parseStringToSExpr) where

import Text.Parsec (parse, try, ParseError)
import Text.Parsec.String (Parser)
import Text.Parsec.Char (oneOf, char, digit, string', anyChar, noneOf, letter)
import Text.Parsec.Combinator (many1, choice, optionMaybe, notFollowedBy)
import Control.Applicative ((<|>), many)
import Control.Monad (void)
import COMPILER.DataType (SExpr(..), UnOp(..), TernaryOp(..), OpBin(..), Type(..))

-- | Parseur pour ignorer les espaces blancs.
--
-- Reconnaît les espaces, les tabulations et les retours à la ligne.
whitespace :: Parser ()
whitespace = void $ many $ oneOf " \n\t"

-- | Supprime les espaces au début d'une chaîne avant d'appliquer un parseur.
--
-- ==== Paramètres
-- - `p` : Le parseur à appliquer après avoir ignoré les espaces.
--
-- ==== Retour
-- Retourne le résultat du parseur `p`.
removeSpaceBegin :: Parser a -> Parser a
removeSpaceBegin p = whitespace *> p

-- | Supprime les espaces à la fin d'une chaîne après avoir appliqué un parseur.
--
-- ==== Paramètres
-- - `p` : Le parseur à appliquer avant d'ignorer les espaces restants.
--
-- ==== Retour
-- Retourne le résultat du parseur `p`.
removeSpaceEnd :: Parser a -> Parser a
removeSpaceEnd p = p <* whitespace

-- | Supprime les espaces au début et à la fin d'une chaîne autour d'un parseur.
--
-- ==== Paramètres
-- - `p` : Le parseur à appliquer.
--
-- ==== Retour
-- Retourne le résultat du parseur `p`.
removeSpaceBeginEnd :: Parser a -> Parser a
removeSpaceBeginEnd p = whitespace *> p <* whitespace

parseChar :: Parser SExpr
parseChar = do
    _ <- char '\''
    content <- anyChar
    _ <- char '\''
    return $ Value (Char content)

-- | Parse un entier (positif ou négatif) et le transforme en S-Expression `SInt`.
--
-- ==== Retour
-- Retourne une S-Expression contenant l'entier.
parseInt :: Parser SExpr
parseInt = try $ do
    sign <- optionMaybe (char '-')
    n <- many1 digit
    case sign of
        Just '-' -> return $ Value $ Integer (negate $ read n)
        _        -> return $ Value $ Integer (read n)

-- | Parse un nombre flottant (positif ou négatif) et le transforme en S-Expression `Float`.
--
-- ==== Retour
-- Retourne une S-Expression contenant le nombre flottant.
parseFloat :: Parser SExpr
parseFloat = try $ do
    sign <- optionMaybe (char '-')
    num <- many1 digit
    _ <- char '.'
    frac <- many1 digit
    case sign of
        Just '-' -> return $ Value (Float (negate $ read (num ++ "." ++ frac)))
        _        -> return $ Value (Float (read (num ++ "." ++ frac)))

-- | Parse une valeur booléenne (`#t` pour vrai, `#f` pour faux).
--
-- ==== Retour
-- Retourne une S-Expression contenant la valeur booléenne.
parseBool :: Parser SExpr
parseBool = do
    b <- removeSpaceBegin (string' "True" <|> string' "False")
    return $ Value $ Bool (b == "True")

parseString :: Parser SExpr
parseString = do
    _ <- char '"'
    content <- many (noneOf "\"")
    _ <- char '"'
    return $ Value (Strings content)

-- | Parse un symbole, composé de lettres, chiffres, et certains caractères spéciaux.
--
-- ==== Retour
-- Retourne une S-Expression contenant le symbole.
parseSymbol :: Parser SExpr
parseSymbol = do
    first <- letter
    rest <- many (letter <|> digit <|> oneOf "_-")
    return $ Sym (first : rest)

specialChar :: Parser SExpr
specialChar = choice [char '(' >> return OpenParenthesis
                    , char ')' >> return CloseParenthesis
                    , char '{' >> return OpenCurly
                    , char '}' >> return CloseCurly
                    , char '[' >> return OpenSquare
                    , char ']' >> return CloseSquare
                    , char ',' >> return Comma
                    , char ';' >> return SemiColon
                    , char ':' >> return Colon
                    , char '.' >> return Period
                    , char '?' >> return QuestionMark
                    , char '+' >> return (Binary Add)
                    , char '-' >> return (Binary Sub)
                    , char '*' >> return (Binary Mul)
                    , char '/' >> return (Binary Div)
                    , char '%' >> return (Binary Mod)
                    , string' "==" >> return (Binary DoubleEq)
                    , string' "=" >> return (Binary Equal)
                    , string' "!=" >> return (Binary NotEq)
                    , string' "!" >> return (Unary BoolNot)
                    , string' "<=" >> return (Binary LowerEq)
                    , string' "<" >> return (Binary Lower)
                    , string' ">=" >> return (Binary GreaterEq)
                    , string' ">" >> return (Binary Greater)
                    , string' "&&" >> notFollowedBy letter >> return (Binary BoolAnd)
                    , string' "||" >> notFollowedBy letter >> return (Binary BoolOr)]

parseSExpr :: Parser SExpr
parseSExpr = removeSpaceBeginEnd $ choice [parseChar
                                         , parseFloat
                                         , parseInt
                                         , parseBool
                                         , parseString
                                         , parseSymbol
                                         , specialChar]

parseStringToSExpr :: String -> Either ParseError [SExpr]
parseStringToSExpr = parse (many parseSExpr) ""
