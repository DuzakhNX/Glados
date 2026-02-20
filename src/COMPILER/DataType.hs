-- |
-- Module      : COMPILER.DataType
-- Description : Définitions des types de données utilisés par le compilateur.
--
-- Ce module contient les structures de données nécessaires pour représenter :
-- - Les types de données manipulés dans les instructions (entiers, booléens, etc.).
-- - Les S-Expressions (SExpr).
-- - L'Abstract Syntax Tree (AST).
-- - Les instructions utilisées par la machine virtuelle (Instruction).
--
-- ==== Fonctionnalités principales
-- - Définition des types unaires et binaires pour les opérations.
-- - Sérialisation et désérialisation des instructions et des types avec la bibliothèque Binary.
-- - Structures adaptées à la génération d'instructions machine à partir d'un AST.

module COMPILER.DataType
    ( Type(..)
    , UnOp(..)
    , TernaryOp(..)
    , OpBin(..)
    , SExpr(..)
    , Ast(..)
    , Instruction(..)
    , Stack
    , Insts
    , Env
    , Value(..)
    , Value'(..)
    , Variable(..)
    ) where

import Data.Int(Int64)
import Data.Binary
import qualified Data.Map.Lazy as Map

-- | Représente les types de données pris en charge par le compilateur.
data Type = Integer Int64
           | Float Double
           | Char Char
           | Bool Bool
           | Strings String
           | Nil
    deriving (Eq, Show)

instance Binary Type where
    put (Integer x) = putWord8 1 >> put x
    put (Float x)   = putWord8 2 >> put x
    put (Char x)    = putWord8 3 >> put x
    put (Bool x)    = putWord8 4 >> put x
    put (Strings x) = putWord8 5 >> put x
    put Nil         = putWord8 6

    get = do
        code <- getWord8
        case code of
            1 -> Integer <$> get
            2 -> Float <$> get
            3 -> Char <$> get
            4 -> Bool <$> get
            5 -> Strings <$> get
            6 -> return Nil
            _ -> fail "Unknown type code"

-- | Définition des opérateurs unaires.
data UnOp = BoolNot
    deriving (Eq, Show)

-- | Définition des opérateurs ternaires (actuellement limité).
data TernaryOp = Ternary
    deriving (Eq, Show)

-- | Définition des opérateurs binaires.
data OpBin = Add        -- ^ Addition (+)
           | Sub        -- ^ Soustraction (-)
           | Mul        -- ^ Multiplication (*)
           | Div        -- ^ Division (/)
           | Mod        -- ^ Modulo (%)
           | Equal      -- ^ Assignation (=)
           | DoubleEq   -- ^ Égalité (==)
           | NotEq      -- ^ Différence (!=)
           | Lower      -- ^ Inférieur (<)
           | LowerEq    -- ^ Inférieur ou égal (<=)
           | Greater    -- ^ Supérieur (>)
           | GreaterEq  -- ^ Supérieur ou égal (>=)
           | BoolAnd    -- ^ Et logique (&&)
           | BoolOr     -- ^ Ou logique (||)
           | Head       -- ^ Renvoie le premier élément d'une liste
    deriving (Eq, Show)

-- | Représentation des S-Expressions (SExpr).
--
-- Utilisées pour parser les expressions issues du langage LISP.
data SExpr = Value Type          -- ^ Valeur simple (entier, chaîne, etc.).
           | Sym String          -- ^ Symbole.
           | OpenParenthesis     -- ^ Parenthèse ouvrante.
           | CloseParenthesis    -- ^ Parenthèse fermante.
           | OpenCurly           -- ^ Accolade ouvrante.
           | CloseCurly          -- ^ Accolade fermante.
           | OpenSquare          -- ^ Crochet ouvrant.
           | CloseSquare         -- ^ Crochet fermant.
           | Comma               -- ^ Virgule.
           | SemiColon           -- ^ Point-virgule.
           | Colon               -- ^ Deux-points.
           | Period              -- ^ Point.
           | QuestionMark        -- ^ Point d'interrogation.
           | Binary OpBin        -- ^ Opérateur binaire.
           | Unary UnOp          -- ^ Opérateur unaire.
           | Nothing             -- ^ Expression vide.
    deriving (Eq, Show)

-- | Représentation de l'Abstract Syntax Tree (AST).
--
-- Utilisé pour structurer les programmes avant leur compilation.
data Ast = Const Type                 -- ^ Constante.
         | List [Ast]                 -- ^ Liste d'AST.
         | Dict [(Ast, Ast)]          -- ^ Dictionnaire clé-valeur.
         | UnaOp UnOp Ast             -- ^ Opérateur unaire appliqué à un AST.
         | TernOp TernaryOp Ast Ast Ast -- ^ Opérateur ternaire.
         | BinaryOp OpBin Ast Ast     -- ^ Opérateur binaire appliqué à deux AST.
         | IndexOf String Ast         -- ^ Index dans une liste.
         | Symbol String              -- ^ Symbole.
         | Function String [Ast]      -- ^ Appel de fonction.
         | FunctionDefine String [String] [Ast] -- ^ Définition d'une fonction.
         | IfBlock (Ast, [Ast]) [(Ast, [Ast])] (Maybe [Ast]) -- ^ Structure conditionnelle.
         | While Ast [Ast]            -- ^ Boucle While.
         | For Ast Ast Ast [Ast]      -- ^ Boucle For.
         | Return Ast                 -- ^ Retour d'une valeur.
         | None                       -- ^ Absence de valeur.
    deriving (Eq, Show)

-- | Représentation des instructions générées par le compilateur.
data Instruction = Push Type                  -- ^ Empiler une valeur.
                 | ADD                        -- ^ Addition.
                 | SUB                        -- ^ Soustraction.
                 | MUL                        -- ^ Multiplication.
                 | DIV                        -- ^ Division.
                 | Eq                         -- ^ Égalité.
                 | Less                       -- ^ Inférieur.
                 | MOD                        -- ^ Modulo.
                 | GT                         -- ^ Supérieur.
                 | LessEq                     -- ^ Inférieur ou égal.
                 | GTEQ                       -- ^ Supérieur ou égal.
                 | And                        -- ^ Et logique.
                 | Or                         -- ^ Ou logique.
                 | Not                        -- ^ Non logique.
                 | Call                       -- ^ Appel de fonction.
                 | Ret                        -- ^ Retour.
                 | JumpIfFalse Int64          -- ^ Saut conditionnel si faux.
                 | PushEnv String             -- ^ Empiler une variable d'environnement.
                 | Load String                -- ^ Charger une variable.
                 | Jump Int64                 -- ^ Saut inconditionnel.
                 | AssignVar String           -- ^ Affectation à une variable.
                 | LIST Int64                 -- ^ Création de liste.
                 | FUNCTION String [String]   -- ^ Définition de fonction.
                 | Index String               -- ^ Index dans une liste.
                 | Move                       -- ^ Déplacement.
                 | NEQ                        -- ^ Différence (!=).
                 | HEAD                       -- ^ Instruction pour `head`.
    deriving (Show, Eq)

instance Binary Instruction where
    put (Push x)                    = putWord8 1 >> put x
    put ADD                         = putWord8 2
    put SUB                         = putWord8 3
    put MUL                         = putWord8 4
    put DIV                         = putWord8 5
    put Eq                          = putWord8 6
    put Less                        = putWord8 7
    put MOD                         = putWord8 8
    put COMPILER.DataType.GT        = putWord8 9
    put LessEq                      = putWord8 10
    put GTEQ                        = putWord8 11
    put And                         = putWord8 12
    put Or                          = putWord8 13
    put Not                         = putWord8 14
    put Call                        = putWord8 15
    put Ret                         = putWord8 16
    put (JumpIfFalse n)             = putWord8 17 >> put n
    put (PushEnv s)                 = putWord8 18 >> put s
    put (Load s)                    = putWord8 19 >> put s
    put (Jump n)                    = putWord8 20 >> put n
    put (AssignVar s)               = putWord8 21 >> put s
    put (LIST n)                    = putWord8 22 >> put n
    put (FUNCTION name args)        = putWord8 23 >> put name >> put args
    put (Index s)                   = putWord8 24 >> put s
    put Move                        = putWord8 25
    put NEQ                         = putWord8 26
    put HEAD                        = putWord8 27

    get = do
        code <- getWord8
        case code of
            1  -> Push <$> get
            2  -> return ADD
            3  -> return SUB
            4  -> return MUL
            5  -> return DIV
            6  -> return Eq
            7  -> return Less
            8  -> return MOD
            9  -> return COMPILER.DataType.GT
            10 -> return LessEq
            11 -> return GTEQ
            12 -> return And
            13 -> return Or
            14 -> return Not
            15 -> return Call
            16 -> return Ret
            17 -> JumpIfFalse <$> get
            18 -> PushEnv <$> get
            19 -> Load <$> get
            20 -> Jump <$> get
            21 -> AssignVar <$> get
            22 -> LIST <$> get
            23 -> FUNCTION <$> get <*> get
            24 -> Index <$> get
            25 -> return Move
            26 -> return NEQ
            27 -> return HEAD
            _  -> fail "Unknown instruction code"

data Value' = V Type
            | List' [Value']
    deriving (Show, Eq)

data Value = Typ Value'
           | Sym' String
           | Index' String Value
    deriving (Show, Eq)

type Stack = [Value]
type Insts = [Instruction]

data Variable = Val Value'
              | Function' [String] Insts
              | FunctionBuilt (Stack -> Env -> IO (Value, Stack))

type Env = Map.Map String Variable
