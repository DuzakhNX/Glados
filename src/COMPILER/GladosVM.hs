module COMPILER.GladosVM where

import COMPILER.DataType (Instruction(..)
                         , Value'(..)
						 , Value(..)
						 , Stack
						 , Insts
						 , Variable(..)
						 , Env
						 , Type(..))
import qualified Data.Map.Lazy as Map
import System.Exit ( exitWith, ExitCode(ExitFailure, ExitSuccess) )
import System.IO

push :: Stack -> Type -> Stack
push s val = (Typ (V val)):s

pushSym :: Stack -> String -> Stack
pushSym s sym = (Sym' sym):s

indexList :: [a] -> Value -> Env -> String -> Either String a
indexList list index env name = case haveValue index env of
    Right (V (Integer i)) -> if length list > fromIntegral i
                            then Right $ list !! fromIntegral i
                            else Left $ "Index out of range for " ++ name
    Left err -> Left err
    _ -> Left "Invalid type for index"

haveValue :: Value -> Env -> Either String Value'
haveValue (Typ x) _ = Right x
haveValue (Sym' s) env = case Map.lookup s env of
    Just (Val x) -> haveValue (Typ x) env
    _ -> Left $ "Undefined variable " ++ s
haveValue (Index' name index) env = case Map.lookup name env of
    Just (Val (V (Strings s))) -> case indexList s index env name of
        Right x -> return (V (Char x))
        Left err -> Left err
    Just (Val (List' l)) -> indexList l index env name
    _ -> Left $ "Undefined variable " ++ name

haveVariable :: Value -> Env -> Either String Variable
haveVariable (Typ x) _ = Right (Val x)
haveVariable (Sym' v) env = case Map.lookup v env of
	Just x  -> Right x
	Nothing -> Left $ "Undefined variable " ++ v
haveVariable (Index' name index) env = case Map.lookup name env of
	Just (Val (V (Strings s))) -> case indexList s index env name of
		Right new_x -> Right (Val (V (Char new_x)))
		Left e -> Left e
	Just (Val (List' x)) -> case indexList x index env name of
		Right x' -> Right (Val x')
		Left e -> Left e
	_ -> Left $ "Undefined variable " ++ name

removeFromStack :: Stack -> Env -> Int -> Either String (Stack, [Value'])
removeFromStack s _ 0 = Right (s, [])
removeFromStack [] _ _ = Right ([], [])
removeFromStack (x:xs) env n = case haveValue x env of
    Right x' -> case removeFromStack xs env (n - 1) of
        Right (final, t) -> Right (final, x':t)
        Left err -> Left err
    Left err' -> Left err'

removeOne :: Stack -> (Value, Stack)
removeOne [] = (Typ (V Nil), [])
removeOne (x:xs) = (x, xs)

opAdd :: Value' -> Value' -> Maybe Value'
opAdd (V (Integer x)) (V (Integer y)) = Just $ V (Integer (x + y))
opAdd (V (Float x)) (V (Float y)) = Just $ V (Float (x + y))
opAdd (V (Integer x)) (V (Float y)) = Just $ V (Float (fromIntegral x + y))
opAdd (V (Float x)) (V (Integer y)) = Just $ V (Float (x + fromIntegral y))
opAdd _ _ = Nothing

opSub :: Value' -> Value' -> Maybe Value'
opSub (V (Integer x)) (V (Integer y)) = Just $ V (Integer (x - y))
opSub (V (Float x)) (V (Float y)) = Just $ V (Float (x - y))
opSub (V (Integer x)) (V (Float y)) = Just $ V (Float (fromIntegral x - y))
opSub (V (Float x)) (V (Integer y)) = Just $ V (Float (x - fromIntegral y))
opSub _ _ = Nothing

opMul :: Value' -> Value' -> Maybe Value'
opMul (V (Integer x)) (V (Integer y)) = Just $ V (Integer (x * y))
opMul (V (Float x)) (V (Float y)) = Just $ V (Float (x * y))
opMul (V (Integer x)) (V (Float y)) = Just $ V (Float (fromIntegral x * y))
opMul (V (Float x)) (V (Integer y)) = Just $ V (Float (x * fromIntegral y))
opMul _ _ = Nothing

opDiv :: Value' -> Value' -> Maybe Value'
opDiv (V (Integer x)) (V (Integer y)) = Just $ V (Integer (x `div` y))
opDiv (V (Float x)) (V (Integer y)) = Just $ V (Float (x / fromIntegral y))
opDiv (V (Integer x)) (V (Float y)) = Just $ V (Float (fromIntegral x / y))
opDiv (V (Float x)) (V (Float y)) = Just $ V (Float (x / y))
opDiv _ _ = Nothing

opMod :: Value' -> Value' -> Maybe Value'
opMod (V (Integer x)) (V (Integer y)) = Just $ V (Integer (x `mod` y))
opMod _ _ = Nothing

opEq :: Value' -> Value' -> Maybe Value'
opEq a b = Just $ V (Bool (a == b))

opNeq :: Value' -> Value' -> Maybe Value'
opNeq a b = Just $ V (Bool (a /= b))

opLess :: Value' -> Value' -> Maybe Value'
opLess (V (Integer x)) (V (Integer y)) = Just $ V (Bool (x < y))
opLess (V (Float x)) (V (Float y)) = Just $ V (Bool (x < y))
opLess (V (Integer x)) (V (Float y)) = Just $ V (Bool (fromIntegral x < y))
opLess (V (Float x)) (V (Integer y)) = Just $ V (Bool (x < fromIntegral y))
opLess (V (Char x)) (V (Char y)) = Just $ V (Bool (x < y))
opLess _ _ = Nothing

opLessEq :: Value' -> Value' -> Maybe Value'
opLessEq (V (Integer x)) (V (Integer y)) = Just $ V (Bool (x <= y))
opLessEq (V (Float x)) (V (Float y)) = Just $ V (Bool (x <= y))
opLessEq (V (Integer x)) (V (Float y)) = Just $ V (Bool (fromIntegral x <= y))
opLessEq (V (Float x)) (V (Integer y)) = Just $ V (Bool (x <= fromIntegral y))
opLessEq (V (Char x)) (V (Char y)) = Just $ V (Bool (x <= y))
opLessEq _ _ = Nothing

opGreater :: Value' -> Value' -> Maybe Value'
opGreater (V (Integer x)) (V (Integer y)) = Just $ V (Bool (x > y))
opGreater (V (Float x)) (V (Float y)) = Just $ V (Bool (x > y))
opGreater (V (Integer x)) (V (Float y)) = Just $ V (Bool (fromIntegral x > y))
opGreater (V (Float x)) (V (Integer y)) = Just $ V (Bool (x > fromIntegral y))
opGreater (V (Char x)) (V (Char y)) = Just $ V (Bool (x > y))
opGreater _ _ = Nothing

opGreaterEq :: Value' -> Value' -> Maybe Value'
opGreaterEq (V (Integer x)) (V (Integer y)) = Just $ V (Bool (x >= y))
opGreaterEq (V (Float x)) (V (Float y)) = Just $ V (Bool (x >= y))
opGreaterEq (V (Integer x)) (V (Float y)) = Just $ V (Bool (fromIntegral x >= y))
opGreaterEq (V (Float x)) (V (Integer y)) = Just $ V (Bool (x >= fromIntegral y))
opGreaterEq (V (Char x)) (V (Char y)) = Just $ V (Bool (x >= y))
opGreaterEq _ _ = Nothing

opAnd :: Value' -> Value' -> Maybe Value'
opAnd (V (Bool a)) (V (Bool b)) = Just $ V (Bool (a && b))
opAnd _ _ = Nothing

opOr :: Value' -> Value' -> Maybe Value'
opOr (V (Bool a)) (V (Bool b)) = Just $ V  (Bool (a || b))
opOr _ _ = Nothing

opList :: Stack -> Env -> Int -> Either String Stack
opList s env n = case removeFromStack s env n of
    Right (fs, list) -> Right (Typ (List' list):fs)
    Left err -> Left err

applyOp :: Stack -> (Value' -> Value' -> Maybe Value') -> Env -> IO Stack
applyOp s op env = case removeFromStack s env 2 of
    Right (fs, [v1, v2]) -> case op v1 v2 of
        Nothing -> hPutStrLn stderr "Invalid types for operation" >> exitWith (ExitFailure 84)
        Just v  -> return $ (Typ v:fs)
    Left e -> hPutStrLn stderr e >> exitWith (ExitFailure 84)
    _ -> hPutStrLn stderr "An unexpected error occur" >> exitWith (ExitFailure 84)

opNot :: Value' -> Maybe Value'
opNot (V (Bool a)) = Just $ V (Bool (not a))
opNot _ = Nothing

applyNotOp :: Stack -> (Value' -> Maybe Value') -> Env -> IO Stack
applyNotOp s op env = case removeFromStack s env 1 of
    Right (fs, [v]) -> case op v of
        Just x -> return ((Typ x):fs)
        _      -> hPutStrLn stderr "Invalid types for operation" >> exitWith (ExitFailure 84)
    Left err -> hPutStrLn stderr err >> exitWith (ExitFailure 84)
    _ -> hPutStrLn stderr "An unexpected error occur" >> exitWith (ExitFailure 84)

attributeList :: Either String Value' -> [Value'] -> Stack -> Env -> String -> IO (Env, Stack)
attributeList (Left e) _ _ _ _ = hPutStrLn stderr e >> exitWith (ExitFailure 84)
attributeList (Right (V (Integer x))) l s env name =
    if length l > fromIntegral x
    then case removeFromStack s env 1 of
        Right (fs, [x']) -> return (Map.insert name (Val (List' l')) env, fs)
            where
                l' = take (fromIntegral x) l ++ [x'] ++ drop (fromIntegral x + 1) l
        Right _ -> hPutStrLn stderr "An unexpected error occur" >> exitWith (ExitFailure 84)
        Left err -> hPutStrLn stderr err >> exitWith (ExitFailure 84)
    else hPutStrLn stderr ("Index out of range for " ++ name) >> exitWith (ExitFailure 84)
attributeList (Right _) _ _ _ name = hPutStrLn stderr "Bad indexation, expecting an integer" >> exitWith (ExitFailure 84)

move :: Stack -> Env -> IO (Env, Stack)
move s env = case removeOne s of
    (Sym' sym, tmp) -> case removeFromStack tmp env 1 of
        Right (fs, [x]) -> return (Map.insert sym (Val x) env, fs)
        Left err -> hPutStrLn stderr err >> exitWith (ExitFailure 84)
        _ -> hPutStrLn stderr "An unexpected error occur" >> exitWith (ExitFailure 84)
    (Typ _, _) -> hPutStrLn stderr "Cannot attribute to that type" >> exitWith (ExitFailure 84)
    (Index' name val, s') -> case Map.lookup name env of
        Nothing -> hPutStrLn stderr ("Undefined variable " ++ name) >> exitWith (ExitFailure 84)
        Just (Val (List' l)) -> attributeList (haveValue val env) l s' env name
        Just _ -> hPutStrLn stderr (name ++ " is not a list, cannot attribute somehting to it via referencing.") >> exitWith (ExitFailure 84)

backTTF :: [a] -> [a] -> Int -> Maybe ([a], [a])
backTTF x y 0 = Just (x, y)
backTTF (x:xs) ys n = backTTF xs (x:ys) (n - 1)
backTTF [] _ _ = Nothing

jumpInstructions :: Insts -> Insts -> Int -> Maybe (Insts, Insts)
jumpInstructions insts past n =
  if n >= 0
  then backTTF insts past (n + 1)
  else case backTTF past insts (-n - 1) of
    Nothing -> Nothing
    Just (newPast, newInsts) -> Just (newInsts, newPast)

jump :: Insts -> Int -> Stack -> Env -> Insts -> IO (Value, Stack)
jump insts n s env past = case jumpInstructions insts past n of
  Nothing -> hPutStrLn stderr "Invalid jump" >> exitWith (ExitFailure 84)
  Just (newInsts, newPast) -> exec newInsts s env newPast

jumpIfFalse :: Insts -> Int -> Stack -> Env -> Insts -> IO (Value, Stack)
jumpIfFalse insts n s env past = case removeFromStack s env 1 of
    Right (fs, [V (Bool True)]) -> jump insts 0 fs env past
    Right (fs, _) -> jump insts n fs env past
    Left err -> hPutStrLn stderr err >> exitWith (ExitFailure 84)

index :: Stack -> String -> Stack
index s name = Index' name val:fs
	where
		(val, fs) = removeOne s

insertArgs :: [String] -> [Value] -> Env -> Either String Env
insertArgs [] [] env = Right env
insertArgs (x:xs) (y:ys) env = case haveVariable y env of
  Right v -> case insertArgs xs ys env of
    Right env' -> Right $ Map.insert x v env'
    Left e   -> Left e
  Left e  -> Left e
insertArgs _ _ env = Right env

callFunc :: [String] -> Insts -> Stack -> Env -> IO (Value, Stack)
callFunc args insts s env = case splitAt (length args) s of
	(l, s') -> (if length l /= length args
				then hPutStrLn stderr "Not enough arguments for function" >> exitWith (ExitFailure 84)
				else (case insertArgs args l env of
					Left e   -> hPutStrLn stderr e >> exitWith (ExitFailure 84)
					Right env' -> exec insts [] env' []
						>>= \(rval, _) -> return (rval, s')))

call :: Stack -> Env -> IO (Value, Stack)
call stack env = case removeOne stack of
	(Sym' func_name, s') -> case Map.lookup func_name env of
                                Nothing -> hPutStrLn stderr ("No function named " ++ func_name) >> exitWith (ExitFailure 84)
                                Just (Function' args insts) -> callFunc args insts s' env
                                Just (FunctionBuilt f) -> f s' env
                                Just _ -> hPutStrLn stderr (func_name ++ " is not a function") >> exitWith (ExitFailure 84)
	(_, _) -> hPutStrLn stderr "Bad function call, not a function" >> exitWith (ExitFailure 84)

exec :: Insts -> Stack -> Env -> Insts -> IO (Value, Stack)
exec ((Push val):insts) s env past = exec insts (push s val) env (Push val:past)
exec ((PushEnv sym):insts) s env past = exec insts (pushSym s sym) env (PushEnv sym:past)
exec (ADD:insts) s env past = do
    s' <- applyOp s opAdd env
    exec insts s' env (ADD:past)
exec (SUB:insts) s env past = do
    s' <- applyOp s opSub env
    exec insts s' env (SUB:past)
exec (MUL:insts) s env past = do
    s' <- applyOp s opMul env
    exec insts s' env (MUL:past)
exec (DIV:insts) s env past = do
    s' <- applyOp s opDiv env
    exec insts s' env (DIV:past)
exec (MOD:insts) s env past = do
    s' <- applyOp s opMod env
    exec insts s' env (MOD:past)
exec (Eq:insts) s env past = do
    s' <- applyOp s opEq env
    exec insts s' env (Eq:past)
exec (NEQ:insts) s env past = do
    s' <- applyOp s opNeq env
    exec insts s' env (NEQ:past)
exec (Less:insts) s env past = do
    s' <- applyOp s opLess env
    exec insts s' env (Less:past)
exec (LessEq:insts) s env past = do
    s' <- applyOp s opLessEq env
    exec insts s' env (LessEq:past)
exec (COMPILER.DataType.GT:insts) s env past = do
    s' <- applyOp s opGreater env
    exec insts s' env (COMPILER.DataType.GT:past)
exec (GTEQ:insts) s env past = do
    s' <- applyOp s opGreaterEq env
    exec insts s' env (GTEQ:past)
exec (And:insts) s env past = do
    s' <- applyOp s opAnd env
    exec insts s' env (And:past)
exec (Or:insts) s env past = do
    s' <- applyOp s opOr env
    exec insts s' env (Or:past)
exec (Not:insts) s env past = do
    s' <- applyNotOp s opNot env
    exec insts s' env (Not:past)
exec ((LIST l):insts) s env past = case opList s env (fromIntegral l) of
    Left err -> hPutStrLn stderr err >> exitWith (ExitFailure 84)
    Right fs -> exec insts fs env (LIST l:past)
exec (Ret:_) (x:xs) env _ = case haveValue x env of
    Left err -> hPutStrLn stderr err >> exitWith (ExitFailure 84)
    Right x' -> return (Typ x', xs)
exec (Ret:_) [] _ _ = hPutStrLn stderr "An unexpected error occur: Invalid return" >> exitWith (ExitFailure 84)
exec [] s _ _ = return (Typ (V Nil), s)
exec (Move:insts) s env past = do
    (nVTab, s') <- move s env
    exec insts s' nVTab (Move:past)
exec ((JumpIfFalse jmp):insts) s env past = jumpIfFalse (JumpIfFalse jmp:insts) (fromIntegral jmp) s env past
exec((Jump jmp):insts) s env past = jump (Jump jmp:insts) (fromIntegral jmp) s env past
exec ((Index nomVar):insts) s env past = exec insts (index s nomVar) env (Index nomVar:past)
exec ((FUNCTION _ _):_) _ _ _ = hPutStrLn stderr "An unexpected error occur: Function define in function" >> exitWith (ExitFailure 84)
exec (Call:insts) s env past = call s env >>= (\(v, new_s) -> exec insts (v:new_s) env (Call:past))
