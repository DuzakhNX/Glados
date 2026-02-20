-- |
-- Module      : COMPILER.WriteByte
-- Description : Lecture et écriture des instructions en bytecode.
--
-- Ce module permet d'écrire une séquence d'instructions en bytecode dans un fichier
-- et de lire des instructions depuis un fichier bytecode. 
--
-- ==== Fonctionnalités principales
-- - Conversion des instructions en bytecode.
-- - Lecture des instructions depuis un fichier bytecode.
module COMPILER.WriteByte (writeBinaryInstructions, readBinaryInstructions) where

import qualified Data.ByteString.Lazy as BL
import COMPILER.DataType (Instruction(..))
import Data.Binary (encode, decode, Word32)
import Data.Binary.Put(putWord32le, runPut)
import Data.Binary.Get(getWord32le, runGet)

magicNumber :: Word32
magicNumber = 0xCADA

version :: Word32
version = 1

-- | Écrit une liste d'instructions en bytecode dans un fichier.
--
-- ==== Paramètres
-- - `[Instruction]` : Liste des instructions à écrire.
-- - `FilePath` : Chemin du fichier de sortie.
--
-- ==== Effets
-- Écrit les données sous forme de bytecode dans le fichier spécifié.
writeBinaryInstructions :: [Instruction] -> FilePath -> IO ()
writeBinaryInstructions instructions path = 
  let header = runPut $ putWord32le magicNumber >> putWord32le version
  in BL.writeFile path (header <> encode instructions)

-- | Lit une liste d'instructions depuis un fichier bytecode.
--
-- ==== Paramètres
-- - `FilePath` : Chemin du fichier d'entrée.
--
-- ==== Retour
-- Retourne une liste d'instructions décodées depuis le fichier.
readBinaryInstructions :: FilePath -> IO [Instruction]
readBinaryInstructions path = do
    contents <- BL.readFile path
    let magic = runGet getWord32le contents
    let ver = runGet getWord32le (BL.drop 4 contents)
    if magic /= magicNumber
      then error "Invalid magic number: not a valid bytecode file"
      else if ver /= version
        then error "Unsupported bytecode version"
        else return (decode (BL.drop 8 contents) :: [Instruction])
