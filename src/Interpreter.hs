module Interpreter
    ( interpretProgram
    , interpretProgramWithLimits
    , evaluateProgram
    , Evaluation(..)
    , Request(..)
    , Limits(..)
    , defaultLimits
    , ExecutionResult(..)
    , RuntimeError(..)
    , RuntimeFault(..)
    ) where

import Lexer (Position)
import Parser
import qualified GuestMemory as Mem
import Typecheck (evalDeclareCount, parsePtrCast, sizeofType, syscallArity)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import qualified Data.ByteString.Char8 as B
import Control.Applicative ((<|>))
import Control.Monad (ap, foldM)
import Data.Bits
import Data.Maybe (fromMaybe)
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
    | StepLimitExceeded
    | CallDepthExceeded
    | DivisionByZero
    | RemainderByZero
    | DivisionOverflow
    | UnknownIdentifier String
    | UnsupportedOperation String
    | InvalidAccess Int
    | InvalidSize
    | ReturnOutsideFunction
    deriving (Eq, Show)

instance Show RuntimeError where
    show (RuntimeError pos fault) = show pos ++ ": runtime error: " ++ message
      where
        message = case fault of
            StackUnderflow op -> "stack underflow in " ++ op
            StepLimitExceeded -> "step limit exceeded"
            CallDepthExceeded -> "call depth limit exceeded"
            DivisionByZero -> "division by zero"
            RemainderByZero -> "remainder by zero"
            DivisionOverflow -> "signed division overflow"
            UnknownIdentifier name -> "unknown identifier or function: " ++ name
            UnsupportedOperation op -> "unsupported operation: " ++ op
            InvalidAccess width -> "invalid memory access (" ++ show width ++ " bytes)"
            InvalidSize -> "invalid allocation size"
            ReturnOutsideFunction -> "return outside function"

type Bindings = Map.Map String Int64
data Environment = Environment
    { functions :: Map.Map String Function
    , globalDefaults :: Bindings
    }

data Limits = Limits
    { stepBudget :: Int
    , maxCallDepth :: Int
    } deriving (Eq, Show)

defaultLimits :: Limits
defaultLimits = Limits 10000000 1024

data State = State
    { stack :: ![Int64]  -- top first
    , globals :: !Bindings
    , locals :: !(Maybe Bindings)
    , memory :: !Mem.Memory
    , objects :: !(Map.Map Position Int64)
    , literals :: !Bindings
    , arguments :: !(Int64, Int64, Int64)
    , stepsLeft :: !Int
    , callsLeft :: !Int
    }

data Outcome = Continue !State | Returned Position !State

type Step = State -> Evaluation State

interpretProgram :: Program -> Either RuntimeError ExecutionResult
interpretProgram = interpretProgramWithLimits defaultLimits

interpretProgramWithLimits :: Limits -> Program -> Either RuntimeError ExecutionResult
interpretProgramWithLimits limits program = collect [] (evaluateProgram limits [] [] program)
  where
    collect :: [String] -> Evaluation ExecutionResult -> Either RuntimeError ExecutionResult
    collect chunks (Done result) = Right result { output = concat (reverse chunks) }
    collect _ (Failed err) = Left err
    collect chunks (Ask req resume) = case req of
        Print bs mem -> collect (B.unpack bs:chunks) (resume (0, mem))
        Syscall 12 [addr] mem -> collect chunks (resume (Mem.changeBreak addr mem))
        Syscall 60 [_] _ -> collect chunks (Done (ExecutionResult [] ""))
        Syscall 1 [1,ptr,n] mem -> case Mem.bytes mem ptr n of
            Just bs -> collect (B.unpack bs:chunks) (resume (n,mem))
            Nothing -> collect chunks (resume (-14,mem))
        Syscall _ _ mem -> collect chunks (resume (-38, mem))

data Request = Print B.ByteString Mem.Memory | Syscall Int64 [Int64] Mem.Memory

data Evaluation a
    = Done a
    | Failed RuntimeError
    | Ask Request ((Int64, Mem.Memory) -> Evaluation a)

instance Functor Evaluation where
    fmap f action = action >>= return . f

instance Applicative Evaluation where
    pure = Done
    (<*>) = ap

instance Monad Evaluation where
    Done x >>= f = f x
    Failed err >>= _ = Failed err
    Ask req resume >>= f = Ask req (\reply -> resume reply >>= f)

evaluateProgram :: Limits -> [B.ByteString] -> [B.ByteString] -> Program -> Evaluation ExecutionResult
evaluateProgram limits args vars (Program funcs stmts) = do
    let table = Map.fromList [(funcName f, f) | f <- funcs]
        env = Environment table (visibleBindings stmts)
        (argv, m) = Mem.putStrings args Mem.empty
        (envp, mem) = Mem.putStrings vars m
        inputs = (fromIntegral (length args), argv, envp)
        initial = State [] Map.empty Nothing mem Map.empty Map.empty inputs
                        (stepBudget limits) (maxCallDepth limits)
    start <- foldM prepare initial stmts
    result <- evalBlock env stmts start
    case result of
        Continue state -> return $ ExecutionResult (stack state) ""
        Returned pos _ -> Failed $ RuntimeError pos ReturnOutsideFunction
  where
    prepare state (SVar name t pos) = declare name t 1 pos state
    prepare state (SDeclare name t count pos) = declareArray name t count pos state
    prepare state _ = Done state

declareArray :: String -> Type -> [Expr] -> Position -> Step
declareArray name t count pos state = case evalDeclareCount pos count of
    Left _ -> Failed $ RuntimeError pos InvalidSize
    Right n -> declare name t n pos state

declare :: String -> Type -> Integer -> Position -> Step
declare name t n pos state
    | size <= 0 || size > 1073741824 = Failed $ RuntimeError pos InvalidSize
    | otherwise =
        let (addr, mem) = case Map.lookup pos (objects state) of
                Just p -> (p, memory state)
                Nothing -> Mem.allocate (fromInteger size) (memory state)
            next = state { objects = Map.insert pos addr (objects state), memory = mem }
        in bind pos (push addr next) name
  where
    size = n * toInteger (fromMaybe 0 (sizeofType t))

-- Match the typechecker's choice of symbols after a two-way branch.
visibleBindings :: [Statement] -> Bindings
visibleBindings = fromMaybe Map.empty . fallthrough
  where
    fallthrough :: [Statement] -> Maybe Bindings
    fallthrough [] = Just Map.empty
    fallthrough (SReturn _ : _) = Nothing
    fallthrough (stmt:rest) = do
        names <- case stmt of
            SVar name _ _ -> Just (Map.singleton name 0)
            SDeclare name _ _ _ -> Just (Map.singleton name 0)
            SLet vars _ -> Just $ Map.fromList [(v, 0) | v <- vars]
            SIf yes (Just no) _ _ ->
                fallthrough (blockStmts yes) <|> fallthrough (blockStmts no)
            _ -> Just Map.empty
        Map.union names <$> fallthrough rest

charge :: Position -> Step
charge pos state
    | stepsLeft state <= 0 = Failed $ RuntimeError pos StepLimitExceeded
    | otherwise = Done state { stepsLeft = stepsLeft state - 1 }

evalBlock :: Environment -> [Statement] -> State -> Evaluation Outcome
evalBlock _ [] state = Done $ Continue state
evalBlock env (stmt:rest) state = do
    outcome <- evalStatement env stmt state
    case outcome of
        Continue next -> evalBlock env rest next
        Returned _ _ -> Done outcome

evalStatement :: Environment -> Statement -> State -> Evaluation Outcome
evalStatement env stmt state = case stmt of
    SExpr expr -> Continue <$> evalExpr env expr state
    SLet names pos -> do
        next <- charge pos state
        Continue <$> foldM (bind pos) next (reverse names)
    SVar name t pos -> Continue <$> (charge pos state >>= declare name t 1 pos)
    SDeclare name t count pos -> Continue <$> (charge pos state >>= declareArray name t count pos)
    SReturn pos -> Returned pos <$> charge pos state
    SIf yes no cond pos -> do
        (flag, next) <- condition env pos cond state
        case if flag then Just yes else no of
            Nothing -> Done $ Continue next
            Just branch -> do
                result <- evalBlock env (blockStmts branch) next
                case result of
                    Returned _ _ -> Done result
                    Continue done -> case no of
                        Nothing -> Done $ Continue (restoreScope Map.empty next done)
                        Just _ | flag -> Done result
                        Just _ -> Done $ Continue (restoreScope (visibleBindings [stmt]) next done)
    SWhile body cond pos -> loop state
      where
        loop current = do
            (flag, next) <- condition env pos cond current
            if not flag then Done $ Continue next else do
                result <- evalBlock env (blockStmts body) next
                case result of
                    Returned _ _ -> Done result
                    Continue done -> loop (restoreScope Map.empty next done)


-- Keep writes to existing slots and only the new names visible after the block.
restoreScope :: Bindings -> State -> State -> State
restoreScope extra before after = case (locals before, locals after) of
    (Just old, Just new) -> after { locals = Just $! keep old new }
    _ -> after { globals = keep (globals before) (globals after) }
  where
    keep old new = Map.intersection new (Map.union old extra)

condition :: Environment -> Position -> [Expr] -> State -> Evaluation (Bool, State)
condition env pos exprs state = do
    start <- charge pos state
    end <- foldM (flip (evalExpr env)) start exprs
    (flag, rest) <- pop pos "condition" end
    return (flag /= 0, rest)

bind :: Position -> State -> String -> Evaluation State
bind pos state name = do
    (value, rest) <- pop pos "let" state
    return $ case locals rest of
        Nothing -> rest { globals = Map.insert name value (globals rest) }
        Just frame -> rest { locals = Just $! Map.insert name value frame }

evalExpr :: Environment -> Expr -> Step
evalExpr env expr initial = case expr of
    EIntLit n pos -> push (fromInteger n) <$> charge pos initial
    EStdop op pos -> charge pos initial >>= evalOp pos op
    EIdent name pos -> do
        state <- charge pos initial
        case lookupBinding env state name of
            Just value -> Done $ push value state
            Nothing -> case Map.lookup name (functions env) of
                Just func -> callFunction env pos func state
                Nothing -> Failed $ RuntimeError pos (UnknownIdentifier name)
    EFloatLit f pos -> push (toBits f) <$> charge pos initial
    ECharLit c pos -> push (fromIntegral (fromEnum c) .&. 255) <$> charge pos initial
    EStringLit s pos -> do
        state <- charge pos initial
        case Map.lookup s (literals state) of
            Just addr -> Done $ push addr state
            Nothing ->
                let (addr, mem) = Mem.putString (B.pack s) (memory state)
                in Done $ push addr state { memory = mem, literals = Map.insert s addr (literals state) }

toBits :: Double -> Int64
toBits = fromIntegral . castDoubleToWord64

fromBits :: Int64 -> Double
fromBits = castWord64ToDouble . fromIntegral

truncateDouble :: Double -> Int64
truncateDouble x
    | isNaN x || x >= limit || x < -limit = minBound
    | otherwise = truncate x
  where
    limit = negate (fromIntegral (minBound :: Int64))

lookupBinding :: Environment -> State -> String -> Maybe Int64
lookupBinding env state name = case locals state of
    Nothing -> global
    Just frame -> Map.lookup name frame <|> global <|> Map.lookup name (globalDefaults env)
  where
    global = Map.lookup name (globals state)

callFunction :: Environment -> Position -> Function -> Step
callFunction env pos func state = do
    let body = blockStmts (funcBody func)
    if callsLeft state <= 0 then Failed $ RuntimeError pos CallDepthExceeded else do
        outcome <- evalBlock env body state { locals = Just Map.empty, objects = Map.empty, callsLeft = callsLeft state - 1 }
        let result = case outcome of
                Continue done -> done
                Returned _ done -> done
        let mem = Map.foldl' (flip Mem.release) (memory result) (objects result)
        return result { locals = locals state, callsLeft = callsLeft state
                      , objects = objects state, memory = mem }

push :: Int64 -> State -> State
push value state = value `seq` state { stack = value : stack state }

pop :: Position -> String -> State -> Evaluation (Int64, State)
pop pos op state = case stack state of
    [] -> Failed $ RuntimeError pos (StackUnderflow op)
    value:rest -> Done (value, state { stack = rest })

evalOp :: Position -> String -> Step
evalOp pos op state = case op of
    "dup" -> unaryStack $ \a rest -> push a (push a rest)
    "drop" -> unaryStack $ \_ rest -> rest
    "print" -> do
        (value, rest) <- pop pos op state
        Ask (Print (B.pack (show value ++ "\n")) (memory rest)) (const (Done rest))
    "argc" -> Done $ push argc state
    "argv" -> Done $ push argv state
    "envp" -> Done $ push envp state
    "int64" -> unary id
    "char" -> unary (.&. 255)
    "float64" -> unary (toBits . fromIntegral)
    "float64-id" -> unary id
    "ftoi" -> unary (truncateDouble . fromBits)
    "f+" -> floating (+)
    "f-" -> floating (-)
    "f*" -> floating (*)
    "f/" -> floating (/)
    "f=" -> floatCompare (==)
    "f!=" -> floatCompare (/=)
    "f<" -> floatCompare (<)
    "f<=" -> floatCompare (<=)
    "f>" -> floatCompare (>)
    "f>=" -> floatCompare (>=)
    "p+1" -> binary (+)
    "p-1" -> binary (-)
    "p+8" -> binary (\p i -> p + 8*i)
    "p-8" -> binary (\p i -> p - 8*i)
    "rp+1" -> binary (+)
    "rp-1" -> binary (flip (-))
    "rp+8" -> binary (\i p -> p + 8*i)
    "rp-8" -> binary (\i p -> p - 8*i)
    "char*" -> readAt 1
    "char&" -> writeAt 1
    _ | op `elem` ["ptr*", "int64*", "float64*"] -> readAt 8
      | op `elem` ["ptr&", "int64&", "float64&"] -> writeAt 8
      | Just _ <- parsePtrCast op -> unary id
      | Just n <- syscallArity op ->
            let (args, below) = splitAt n (stack state)
            in case below of
                [] -> Failed $ RuntimeError pos (StackUnderflow op)
                number:rest -> Ask (Syscall number (reverse args) (memory state)) $
                    \(value, mem) -> Done $ push value state { memory = mem, stack = rest }
    "swap" -> withTwo $ \a b rest -> Done $ push a (push b rest)
    "over" -> withTwo $ \a _ _ -> Done $ push a state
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
    _ -> Failed $ RuntimeError pos (UnsupportedOperation op)
  where
    (argc, argv, envp) = arguments state
    floating f = binary $ \a b -> toBits (f (fromBits a) (fromBits b))
    floatCompare f = comparison $ \a b -> f (fromBits a) (fromBits b)
    readAt width = do
        (addr, rest) <- pop pos op state
        case Mem.load (memory rest) addr width of
            Just value -> Done $ push value rest
            Nothing -> Failed $ RuntimeError pos (InvalidAccess width)
    writeAt width = withTwo $ \addr value rest ->
        case Mem.store (memory rest) addr width value of
            Just mem -> Done rest { memory = mem }
            Nothing -> Failed $ RuntimeError pos (InvalidAccess width)

    unaryStack f = do
        (a, rest) <- pop pos op state
        return $ f a rest

    withTwo f = do
        (rhs, rest) <- pop pos op state
        (lhs, remaining) <- pop pos op rest
        f lhs rhs remaining

    unary f = unaryStack $ \a rest -> push (f a) rest
    binary f = withTwo $ \a b rest -> Done $ push (f a b) rest
    comparison f = binary $ \a b -> boolean (f a b)
    boolean value = if value then 1 else 0
    shiftCount n = fromIntegral (n .&. 63)

    divide f zeroFault = withTwo $ \a b rest ->
        if b == 0 then Failed $ RuntimeError pos zeroFault
        else if a == minBound && b == -1 then Failed $ RuntimeError pos DivisionOverflow
        else Done $ push (f a b) rest
