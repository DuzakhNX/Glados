module Main (main) where

import LISP.Interpreter (interpreter)
import System.Environment ( getArgs )
import System.IO
import COMPILER.Args ( Args(..), parseArgs, Mode(..) )
import COMPILER.Parser ( parseStringToSExpr )
import System.Exit ( exitWith, ExitCode(ExitFailure) )
import Data.Maybe ( fromJust )
import COMPILER.SexprToAst ( sexprToAst, finalSExprToAst )
import COMPILER.AstToInstructions (astToInstruction)
import COMPILER.DataType (Instruction(..), Value'(..), Value(..), Stack(..), Insts(..), Variable(..), Env(..), Type(..))
import COMPILER.WriteByte (writeBinaryInstructions, readBinaryInstructions)
import COMPILER.GladosVM
import COMPILER.Builtins (builtins)
import qualified Data.Map.Lazy as Map

openFile' :: String -> IOMode -> IO Handle
openFile' file mode | file == "stdin" = return stdin
                    | file == "stdout" = return stdout
                    | otherwise = openFile file mode

printInstruction :: [Instruction] -> FilePath -> String -> IO ()
printInstruction [] file s = writeFile file s
printInstruction (x@(FUNCTION _ _):xs) file s = printInstruction xs file (s ++ "\n" ++ (show x) ++ "\n")
printInstruction (x:xs) file s = printInstruction xs file (s ++ "    " ++ (show x) ++ "\n")

compilerToInstMode :: String -> String -> IO ()
compilerToInstMode input output = do
    inputFile <- openFile' input ReadMode
    --outputFile <- openFile' output WriteMode
    code <- hGetContents inputFile
    case (parseStringToSExpr code) of
        Right sexprs -> case sexprToAst sexprs of
            Right ast -> case finalSExprToAst ast of
                Right astt -> printInstruction (astToInstruction astt []) output ""
                Left err'' -> hPutStrLn stderr err'' >> exitWith (ExitFailure 84)
            Left err' -> hPutStrLn stderr err' >> exitWith (ExitFailure 84)
        Left err -> hPutStrLn stderr "Parsing source code to SExpr failed!" >> exitWith (ExitFailure 84)

compilerToBC :: String -> String -> IO ()
compilerToBC input output = do
    inputFile <- openFile' input ReadMode
    --outputFile <- openFile' output WriteMode
    code <- hGetContents inputFile
    case (parseStringToSExpr code) of
        Right sexprs -> case sexprToAst sexprs of
            Right ast -> case finalSExprToAst ast of
                Right astt -> writeBinaryInstructions (astToInstruction astt []) output
                Left err'' -> hPutStrLn stderr err'' >> exitWith (ExitFailure 84)
            Left err' -> hPutStrLn stderr err' >> exitWith (ExitFailure 84)
        Left err -> hPutStrLn stderr "Parsing source code to SExpr failed!" >> exitWith (ExitFailure 84)

getInstructions :: [Instruction] -> [Instruction] -> [Instruction]
getInstructions [] funcInsts = funcInsts
getInstructions ((FUNCTION _ _):_) funcInsts = funcInsts
getInstructions (x:xs) funcInsts = getInstructions xs (funcInsts ++ [x])

addFunctionEnv :: [Instruction] -> Env -> Env
addFunctionEnv [] env = env
addFunctionEnv ((FUNCTION name args):xs) env = addFunctionEnv xs env'
    where
        env' = Map.insert name (Function' args (getInstructions xs [])) env
addFunctionEnv (_:xs) env = addFunctionEnv xs env

vmexecutor :: String -> String -> IO ()
vmexecutor input output = do
    insts <- readBinaryInstructions input
    let env = addFunctionEnv insts builtins
    case Map.lookup "main" env of
        Nothing -> hPutStrLn stderr "Cannot execute the file. No main function found" >> exitWith (ExitFailure 84)
        Just (Function' _ mainInsts) -> do
            exec mainInsts [] env []
            return ()

main :: IO ()
main = do
    argsCmd <- getArgs
    case parseArgs argsCmd of
        Left err -> hPutStrLn stderr err >> exitWith (ExitFailure 84)
        Right args -> do
            case args of
                (Args { mode = Just Lisp }) -> interpreter
                (Args { mode = Just CompilerToBC }) -> compilerToBC inputF outputF
                (Args { mode = Just CompilerToInst }) -> compilerToInstMode inputF outputF
                (Args { mode = Just VmExecutor }) -> vmexecutor inputF outputF
                (Args { mode = Nothing }) -> undefined
            where
                inputF = fromJust $ input args
                outputF = fromJust $ output args
