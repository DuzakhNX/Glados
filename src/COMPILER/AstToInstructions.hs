-- |
-- Module      : COMPILER.AstToInstructions
-- Description : Conversion des AST en instructions de bas niveau.
--
-- Ce module fournit les outils pour transformer un Abstract Syntax Tree (AST)
-- en une séquence d'instructions utilisables par la machine virtuelle ou le compilateur.
-- Il inclut la gestion des boucles, conditions, opérateurs, et autres constructions.
--
-- ==== Fonctionnalités principales
-- - Conversion des expressions AST en instructions.
-- - Génération des instructions pour les structures de contrôle.
-- - Support des opérateurs unaires et binaires.
module COMPILER.AstToInstructions (astToInstruction) where

import COMPILER.DataType (Ast(..), UnOp(..), OpBin(..), Instruction(..), Type(Bool))
import Data.Int (Int64)
import qualified Data.Bifunctor

-- | Convertit un opérateur unaire en une instruction.
--
-- ==== Paramètres
-- - `UnOp` : L'opérateur unaire à convertir.
--
-- ==== Retour
-- Retourne une instruction correspondante à l'opérateur unaire.
unInst :: UnOp -> Instruction
unInst BoolNot = Not

-- | Convertit un opérateur binaire en une instruction.
--
-- ==== Paramètres
-- - `OpBin` : L'opérateur binaire à convertir.
--
-- ==== Retour
-- Retourne une instruction correspondante à l'opérateur binaire.
opBinToInst :: OpBin -> Instruction
opBinToInst Add = ADD
opBinToInst Sub = SUB
opBinToInst Mul = MUL
opBinToInst Div = DIV
opBinToInst Mod = MOD
opBinToInst Equal = Move
opBinToInst DoubleEq = Eq
opBinToInst NotEq = NEQ
opBinToInst Lower = Less
opBinToInst LowerEq = LessEq
opBinToInst Greater = COMPILER.DataType.GT
opBinToInst GreaterEq = GTEQ
opBinToInst BoolAnd = And
opBinToInst BoolOr = Or
opBinToInst Head = HEAD

-- | Génère les instructions pour une boucle `while`.
--
-- ==== Paramètres
-- - `Ast` : Condition de la boucle.
-- - `[Ast]` : Liste d'instructions dans le corps de la boucle.
--
-- ==== Retour
-- Une liste d'instructions représentant la boucle `while`.
forWhileToInst :: Ast -> [Ast] -> [Instruction]
forWhileToInst cond block = condInst ++ [JumpIfFalse toEnd] ++ blockInst ++ [Jump toStart]
    where
        condInst = astToInstruction [cond] []
        blockInst = astToInstruction block []
        toEnd = fromIntegral (length blockInst + 1)
        toStart = fromIntegral $ -(length blockInst + length condInst + 2)

-- | Génère les instructions pour une structure `if`.
--
-- ==== Paramètres
-- - `[(Ast, [Ast])]` : Liste des branches `if` et leurs corps respectifs.
-- - `Maybe [Ast]` : Corps du bloc `else`, s'il existe.
--
-- ==== Retour
-- Une liste d'instructions représentant la structure `if`.
ifBlockToInst' :: [(Ast, [Ast])] -> Int64 -> Int64 -> [Instruction]
ifBlockToInst' [] _ _ = []
ifBlockToInst' ((condAst, blockAst) : xs) endPos curPos = currentInst ++ ifBlockToInst' xs endPos (curPos + fromIntegral (length condInst) + 2 + fromIntegral (length blockInst))
    where 
        condInst = astToInstruction [condAst] []
        blockInst = astToInstruction blockAst []
        currentInst = condInst ++ JumpIfFalse toEndOfBlock : blockInst ++ [Jump toEnd]
        toEndOfBlock = fromIntegral (length blockInst) + 1
        toEnd = endPos - (curPos + fromIntegral (length condInst) + 2 + fromIntegral (length blockInst))

ifBlockToInst :: [(Ast, [Ast])] -> Maybe [Ast] -> [Instruction]
ifBlockToInst ifCond elseCond = case elseCond of
    Nothing -> ifBlockToInst' ifCond size 0
    Just block -> ifBlockToInst (ifCond ++ [(Const (Bool True), block)]) Nothing
    where
        size = fromIntegral $ length ifCond * 2 + sum (map (\(ifCond, block) -> length (astToInstruction [ifCond] []) + length (astToInstruction block [])) ifCond)

-- | Convertit une liste d'AST en une liste d'instructions.
--
-- Cette fonction parcourt récursivement les AST et génère des instructions
-- correspondantes pour chaque type d'AST.
--
-- ==== Paramètres
-- - `[Ast]` : La liste des AST à convertir.
-- - `[Instruction]` : La liste accumulée d'instructions (initialement vide).
--
-- ==== Retour
-- Une liste d'instructions générées à partir des AST.
astToInstruction :: [Ast] -> [Instruction] -> [Instruction]
astToInstruction [] inst = inst
astToInstruction ((Const c) : xs) inst = astToInstruction xs (inst ++ [Push c])
astToInstruction ((List l) : xs) inst = astToInstruction xs (inst ++ (astToInstruction (reverse l) []) ++ [LIST (fromIntegral (length l))])
astToInstruction ((UnaOp op eval) : xs) inst = astToInstruction xs (inst ++ (astToInstruction [eval] []) ++ [unInst op])
astToInstruction ((BinaryOp op n1 n2) : xs) inst = astToInstruction xs (inst ++ (astToInstruction [n2] [] ++ astToInstruction [n1] [] ++ [opBinToInst op]))
astToInstruction ((IndexOf s i) : xs) inst = astToInstruction xs (inst ++ (astToInstruction [i] []) ++ [Index s])
astToInstruction ((Symbol s) : xs) inst = astToInstruction xs (inst ++ [PushEnv s])
astToInstruction ((Function name args) : xs) inst = astToInstruction xs (inst ++ ((astToInstruction (reverse args) []) ++ [PushEnv name] ++ [Call]))
astToInstruction ((FunctionDefine name args block) : xs) inst = astToInstruction xs (inst ++ [FUNCTION name args] ++ (astToInstruction block []))
astToInstruction ((While cond block) : xs) inst = astToInstruction xs (inst ++ (forWhileToInst cond block))
astToInstruction ((For ini cond inc block) : xs) inst = astToInstruction xs (inst ++ (astToInstruction [ini] []) ++ (forWhileToInst cond (block ++ [inc])))
astToInstruction ((Return ret) : xs) inst = astToInstruction xs (inst ++ (astToInstruction [ret] []) ++ [Ret])
astToInstruction (None : xs) inst = astToInstruction xs inst
astToInstruction ((IfBlock x y z) : xs) inst = astToInstruction xs (inst ++ (ifBlockToInst (x : y) z))
astToInstruction ((TernOp _ n1 n2 n3) : xs) inst = astToInstruction ((IfBlock (n1, [n2]) [] (Just [n3])) : xs) inst
astToInstruction (_ : xs) inst = astToInstruction xs inst
