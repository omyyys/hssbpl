module Interpreter
    ( interpretProgram
    , ExecutionResult(..)
    , RuntimeError(..)
    , RuntimeFault(..)
    ) where

import Lexer (Position)
import Parser

import Control.Applicative ((<|>))
import Control.Monad (foldM)
import Data.Bits
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)

data ExecutionResult = ExecutionResult
    { finalStack :: [Int64]
    , output :: String
    } deriving (Eq, Show)

data RuntimeError = RuntimeError Position RuntimeFault deriving (Eq)

data RuntimeFault
    = StackUnderflow String
    | DivisionByZero
    | RemainderByZero
    | DivisionOverflow
    | UnknownIdentifier String
    | UnsupportedOperation String
    | UnsupportedStatement String
    deriving (Eq, Show)

instance Show RuntimeError where
    show (RuntimeError pos fault) = show pos ++ ": runtime error: " ++ message
      where
        message = case fault of
            StackUnderflow op -> "stack underflow in " ++ op
            DivisionByZero -> "division by zero"
            RemainderByZero -> "remainder by zero"
            DivisionOverflow -> "signed division overflow"
            UnknownIdentifier name -> "unknown identifier or function: " ++ name
            UnsupportedOperation op -> "unsupported operation: " ++ op
            UnsupportedStatement stmt -> "unsupported statement: " ++ stmt

type Bindings = Map.Map String Int64
data Environment = Environment
    { functions :: Map.Map String Function
    , globalDefaults :: Bindings
    }

data State = State
    { stack :: [Int64]  -- top first
    , globals :: Bindings
    , locals :: Maybe Bindings
    , printed :: [Int64]
    }

type Step = State -> Either RuntimeError State

interpretProgram :: Program -> Either RuntimeError ExecutionResult
interpretProgram (Program funcs stmts) = do
    let table = Map.fromList [(funcName f, f) | f <- funcs]
        -- Functions can read zero-initialized global slots before main binds them.
        defaults = Map.fromList [(name, 0) | SLet names _ <- stmts, name <- names]
        env = Environment table defaults
        initial = State [] Map.empty Nothing []
    state <- evalBlock env stmts initial
    return $ ExecutionResult (stack state) (unlines (map show (reverse (printed state))))

evalBlock :: Environment -> [Statement] -> Step
evalBlock _ [] state = Right state
evalBlock _ (SReturn pos : _) state = case locals state of
    Just _ -> Right state
    Nothing -> Left $ RuntimeError pos (UnsupportedStatement "return outside function")
evalBlock env (stmt:rest) state = do
    next <- case stmt of
        SExpr expr -> evalExpr env expr state
        SLet names pos -> foldM (bind pos) state (reverse names)
        SVar _ _ pos -> unsupported pos "var"
        SDeclare _ _ _ pos -> unsupported pos "declare"
        SIf _ _ _ pos -> unsupported pos "if"
        SWhile _ _ pos -> unsupported pos "while"
    evalBlock env rest next
  where
    unsupported pos name = Left $ RuntimeError pos (UnsupportedStatement name)

bind :: Position -> State -> String -> Either RuntimeError State
bind pos state name = do
    (value, rest) <- pop pos "let" state
    return $ case locals rest of
        Nothing -> rest { globals = Map.insert name value (globals rest) }
        Just frame -> rest { locals = Just (Map.insert name value frame) }

evalExpr :: Environment -> Expr -> Step
evalExpr env expr state = case expr of
    EIntLit n _ -> Right $ push (fromInteger n) state
    EStdop op pos -> evalOp pos op state
    EIdent name pos ->
        case lookupBinding env state name of
            Just value -> Right $ push value state
            Nothing -> case Map.lookup name (functions env) of
                Just func -> callFunction env func state
                Nothing -> Left $ RuntimeError pos (UnknownIdentifier name)
    EFloatLit _ pos -> unsupported pos "float literal"
    ECharLit _ pos -> unsupported pos "character literal"
    EStringLit _ pos -> unsupported pos "string literal"
  where
    unsupported pos name = Left $ RuntimeError pos (UnsupportedOperation name)

lookupBinding :: Environment -> State -> String -> Maybe Int64
lookupBinding env state name = case locals state of
    Nothing -> global
    Just frame -> Map.lookup name frame <|> global <|> Map.lookup name (globalDefaults env)
  where
    global = Map.lookup name (globals state)

callFunction :: Environment -> Function -> Step
callFunction env func state = do
    let body = blockStmts (funcBody func)
    result <- evalBlock env body state { locals = Just Map.empty }
    return result { locals = locals state }

push :: Int64 -> State -> State
push value state = state { stack = value : stack state }

pop :: Position -> String -> State -> Either RuntimeError (Int64, State)
pop pos op state = case stack state of
    [] -> Left $ RuntimeError pos (StackUnderflow op)
    value:rest -> Right (value, state { stack = rest })

evalOp :: Position -> String -> Step
evalOp pos op state = case op of
    "dup" -> unaryStack $ \a rest -> push a (push a rest)
    "drop" -> unaryStack $ \_ rest -> rest
    "print" -> unaryStack $ \a rest -> rest { printed = a : printed rest }
    "swap" -> withTwo $ \a b rest -> Right $ push a (push b rest)
    "over" -> withTwo $ \a _ _ -> Right $ push a state
    "reach" -> withTwo $ \b c rest -> do
        (a, remaining) <- pop pos op rest
        return $ push a (push c (push b remaining))
    "+" -> binary (+)
    "-" -> binary (-)
    "*" -> binary (*)
    "/" -> divide quot DivisionByZero
    "%" -> divide rem RemainderByZero
    "=" -> comparison (==)
    "!=" -> comparison (/=)
    "<" -> comparison (<)
    "<=" -> comparison (<=)
    ">" -> comparison (>)
    ">=" -> comparison (>=)
    "!" -> unary (boolean . (== 0))
    "&&" -> comparison $ \a b -> a /= 0 && b /= 0
    "||" -> comparison $ \a b -> a /= 0 || b /= 0
    "&" -> binary (.&.)
    "|" -> binary (.|.)
    "~" -> unary complement
    "<<" -> binary $ \a b -> shiftL a (shiftCount b)
    ">>" -> binary $ \a b -> fromIntegral (shiftR (fromIntegral a :: Word64) (shiftCount b))
    _ -> Left $ RuntimeError pos (UnsupportedOperation op)
  where
    unaryStack f = do
        (a, rest) <- pop pos op state
        return $ f a rest

    withTwo f = do
        (rhs, rest) <- pop pos op state
        (lhs, remaining) <- pop pos op rest
        f lhs rhs remaining

    unary f = unaryStack $ \a rest -> push (f a) rest
    binary f = withTwo $ \a b rest -> Right $ push (f a b) rest
    comparison f = binary $ \a b -> boolean (f a b)
    boolean value = if value then 1 else 0
    shiftCount n = fromIntegral (n .&. 63)

    divide f zeroFault = withTwo $ \a b rest ->
        if b == 0 then Left $ RuntimeError pos zeroFault
        else if a == minBound && b == -1 then Left $ RuntimeError pos DivisionOverflow
        else Right $ push (f a b) rest
