module COMPILER.Builtins (builtins) where

import COMPILER.GladosVM
import COMPILER.DataType
import System.Exit ( exitWith, ExitCode(ExitFailure, ExitSuccess) )
import System.IO
import qualified Data.Map.Lazy as Map

builtins :: Env
builtins = Map.fromList
           [ ("print", FunctionBuilt printFunc)
           , ("head", FunctionBuilt headFunc)
           , ("tail", FunctionBuilt tailFunc)
           , ("length", FunctionBuilt lengthFunc)]

printList :: [Value'] -> Int -> String
printList [] _ = "]"
printList list 0 = "[" ++ printList list 1
printList [x] n = printValue' x ++ printList [] (n + 1)
printList (x:xs) n = printValue' x ++ ", " ++ printList xs (n + 1)

printValue :: Type -> String
printValue (Integer i) = show i
printValue (Float f) = show f
printValue (Strings s) = s
printValue (Char c) = show c
printValue (Bool b) = show b
printValue Nil = "nil"

printValue' :: Value' -> String
printValue' (V x) = printValue x
printValue' (List' list) = printList list 0

printFunc :: Stack -> Env -> IO (Value, Stack)
printFunc s env = case removeFromStack s env 1 of
  Right (f, [x]) -> putStrLn (printValue' x) >> return (Typ (V Nil), f)
  Right (_, _)   -> hPutStrLn stderr "Invalid number of argument" >> exitWith (ExitFailure 84)
  Left e         -> hPutStrLn stderr e >> exitWith (ExitFailure 84)

headFunc :: Stack -> Env -> IO (Value, Stack)
headFunc s env = case removeFromStack s env 1 of
  Right (fs, [List' (x:_)]) -> return (Typ x, fs)
  Right (fs, [V (Strings (x:_))]) -> return (Typ (V (Char x)), fs)
  Right _ -> hPutStrLn stderr "Invalid type pass to head" >> exitWith (ExitFailure 84)
  Left err -> hPutStrLn stderr err >> exitWith (ExitFailure 84)

tailFunc :: Stack -> Env -> IO (Value, Stack)
tailFunc s env = case removeFromStack s env 1 of
  Right (fs, [List' (_:xs)]) -> return (Typ (List' xs), fs)
  Right (fs, [V (Strings (_:xs))]) -> return (Typ (V (Strings xs)), fs)
  Right _ -> hPutStrLn stderr "Invalid type pass to tail" >> exitWith (ExitFailure 84)
  Left err -> hPutStrLn stderr err >> exitWith (ExitFailure 84)

lengthFunc :: Stack -> Env -> IO (Value, Stack)
lengthFunc s env = case removeFromStack s env 1 of
  Right (fs, [List' t]) -> return (Typ (V (Integer (fromIntegral (length t)))), fs)
  Right (fs, [V (Strings t)]) -> return (Typ (V (Integer (fromIntegral (length t)))), fs)
  Right _ -> hPutStrLn stderr "Invalid type pass to length" >> exitWith (ExitFailure 84)
  Left err -> hPutStrLn stderr err >> exitWith (ExitFailure 84)
