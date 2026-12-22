module Typecheck
    ( typecheckProgram
    , lowerUnsafe
    , TypeError(..)
    , parsePtrCast
    , syscallArity
    , sizeofType
    , evalDeclareCount
    ) where

import qualified Eval
import Parser
import Lexer (Token(..), TokenType(..), Position(..))
import qualified Data.Map as Map
import Data.List (intercalate, stripPrefix)
import Data.Bifunctor (first)
import Control.Monad (when)
import Control.Applicative ((<|>))

data TypeError = TypeError Position String deriving (Eq)

instance Show TypeError where
    show (TypeError pos msg) = show pos ++ ": type error: " ++ msg

type TypeStack = [Type]
type SymbolTable = Map.Map String Type
type FunctionTable = Map.Map String TypeSig

data TypecheckState = TypecheckState
    { tcStack :: TypeStack
    , tcLayouts :: Layouts
    , tcUnsafe :: Bool
    , tcSymbols :: SymbolTable
    , tcFunctions :: FunctionTable
    , tcGlobalSymbols :: SymbolTable
    , tcInFunction :: Bool
    , tcExpectedOutputs :: [Type]
    , tcTerminated :: Bool
    } deriving (Show)

initialState :: TypecheckState
initialState = TypecheckState
    { tcStack = []
    , tcLayouts = Map.empty
    , tcUnsafe = False
    , tcSymbols = Map.empty
    , tcFunctions = Map.empty
    , tcGlobalSymbols = Map.empty
    , tcInFunction = False
    , tcExpectedOutputs = []
    , tcTerminated = False
    }

typecheckProgram :: ParsedProgram -> Either TypeError Program
typecheckProgram = lowerProgram False

-- Keep the raw codegen path for existing unsafe programs. Structs still
-- need stack information to select memory widths and pointer strides.
lowerUnsafe :: ParsedProgram -> Either TypeError Program
lowerUnsafe parsed@(ParsedProgram layouts prog)
    | Map.null layouts = Right prog
    | otherwise = lowerProgram True parsed

lowerProgram :: Bool -> ParsedProgram -> Either TypeError Program
lowerProgram unsafe (ParsedProgram layouts prog) =
    let state0 = initialState { tcLayouts = layouts, tcUnsafe = unsafe }
        state1 = foldl collectFunctionSig state0 (progFuncs prog)
    in do
        (checkedMain, stateAfterMain) <- typecheckStatements (progMain prog) state1
        checkedFuncs <- mapM (typecheckFunction stateAfterMain) (progFuncs prog)
        return prog { progFuncs = checkedFuncs, progMain = checkedMain }

collectFunctionSig :: TypecheckState -> Function -> TypecheckState
collectFunctionSig state func =
    state { tcFunctions = Map.insert (funcName func) (funcSig func) (tcFunctions state) }

typecheckFunction :: TypecheckState -> Function -> Either TypeError Function
typecheckFunction state func = do
    let sig = funcSig func
        inputTypes = sigInputs sig
        expectedOutputs = sigOutputs sig
        state1 = state
            { tcStack = reverse inputTypes
            , tcSymbols = Map.empty
            , tcInFunction = True
            , tcExpectedOutputs = expectedOutputs
            , tcTerminated = False
            }

    (checkedBody, finalState) <- typecheckBlock (funcBody func) state1

    when (not (tcUnsafe state || tcTerminated finalState) && tcStack finalState /= expectedOutputs) $
        Left $ TypeError (funcPos func) $
            "function " ++ funcName func ++ " has incorrect output types\n" ++
            "  expected: " ++ showTypeStack expectedOutputs ++ "\n" ++
            "  actual:   " ++ showTypeStack (tcStack finalState)
    let loweredSig = TypeSig (map storageType inputTypes) (map storageType expectedOutputs)
    return func { funcSig = loweredSig, funcBody = checkedBody }

typecheckBlock :: Block -> TypecheckState -> Either TypeError (Block, TypecheckState)
typecheckBlock (Block stmts pos) state = do
    (checkedStmts, finalState) <- typecheckStatements stmts state
    return (Block checkedStmts pos, finalState)

typecheckStatements :: [Statement] -> TypecheckState -> Either TypeError ([Statement], TypecheckState)
typecheckStatements [] state = return ([], state)
typecheckStatements _  state | tcTerminated state = return ([], state)
typecheckStatements (stmt:stmts) state = do
    (checkedStmt, state1) <- typecheckStatement stmt state
    (checkedRest, state2) <- typecheckStatements stmts state1
    return (checkedStmt ++ checkedRest, state2)

typecheckStatement :: Statement -> TypecheckState -> Either TypeError ([Statement], TypecheckState)

typecheckStatement (SExpr expr) state = do
    (checked, next) <- typecheckExpr expr state
    return (map SExpr checked, next)

typecheckStatement (SReturn pos) state =
    if not (tcInFunction state)
        then Left $ TypeError pos "return outside of function"
        else
            let expected = tcExpectedOutputs state
                actual   = tcStack state
            in
            if not (tcUnsafe state) && actual /= expected
                then Left $ TypeError pos $
                    "return has incorrect stack types\n" ++
                    "  expected: " ++ showTypeStack expected ++ "\n" ++
                    "  actual:   " ++ showTypeStack actual
                else
                    return ([SReturn pos], state { tcTerminated = True })

typecheckStatement (SLet vars pos) state = do
    let stack = tcStack state
    if length vars > length stack
        then Left $ TypeError pos $
            "let binding requires " ++ show (length vars) ++ " values but stack only has " ++
            show (length stack) ++ " elements"
        else do
            let (types, restStack) = splitAt (length vars) stack
                bindings = zip (reverse vars) types
                newSymbols = foldl (\m (v, t) -> Map.insert v t m) (tcSymbols state) bindings
                globalSyms = if tcInFunction state
                    then tcGlobalSymbols state
                    else foldl (\m (v, t) -> Map.insert v t m) (tcGlobalSymbols state) bindings

            return ([SLet vars pos], state
                { tcStack = restStack
                , tcSymbols = newSymbols
                , tcGlobalSymbols = globalSyms
                })

typecheckStatement (SVar name t pos) state =
    checkStorage name t Nothing pos state

typecheckStatement (SDeclare name t count pos) state =
    checkStorage name t (Just count) pos state

typecheckStatement (SIf thenBlock elseBlock cond pos) state = do
    (checkedCond, state1) <- typecheckExprs cond state
    case tcStack state1 of
        [] -> Left $ TypeError pos "if condition produces no value"
        (_:restStack) -> do
            let state2 = state1 { tcStack = restStack }
            (checkedThen, thenState) <- typecheckBlock thenBlock state2

            case elseBlock of
                Nothing ->
                    if tcTerminated thenState
                        then return ([SIf checkedThen Nothing checkedCond pos], state2)
                        else
                            if not (tcUnsafe state) && tcStack thenState /= tcStack state2
                                then Left $ TypeError pos $
                                    "if without else must not change stack\n" ++
                                    "  before: " ++ showTypeStack (tcStack state2) ++ "\n" ++
                                    "  after:  " ++ showTypeStack (tcStack thenState)
                                else return ([SIf checkedThen Nothing checkedCond pos], state2)

                Just elseBlk -> do
                    (checkedElse, elseState) <- typecheckBlock elseBlk state2

                    case (tcTerminated thenState, tcTerminated elseState) of
                        (False, False) ->
                            if not (tcUnsafe state) && tcStack thenState /= tcStack elseState
                                then Left $ TypeError pos $
                                    "if/else branches have different stack effects\n" ++
                                    "  then: " ++ showTypeStack (tcStack thenState) ++ "\n" ++
                                    "  else: " ++ showTypeStack (tcStack elseState)
                                else return ([SIf checkedThen (Just checkedElse) checkedCond pos], thenState)

                        (True, False) ->
                            return ([SIf checkedThen (Just checkedElse) checkedCond pos], elseState)

                        (False, True) ->
                            return ([SIf checkedThen (Just checkedElse) checkedCond pos], thenState)

                        (True, True) ->
                            return ([SIf checkedThen (Just checkedElse) checkedCond pos], state2 { tcTerminated = True })

typecheckStatement (SWhile body cond pos) state = do
    (checkedCond, state1) <- typecheckExprs cond state
    case tcStack state1 of
        [] -> Left $ TypeError pos "while condition produces no value"
        (_:restStack) -> do
            let state2 = state1 { tcStack = restStack }
            (checkedBody, bodyState) <- typecheckBlock body state2

            if not (tcUnsafe state || tcTerminated bodyState) && tcStack bodyState /= tcStack state2
                then Left $ TypeError pos $
                    "while loop body changes stack\n" ++
                    "  before: " ++ showTypeStack (tcStack state2) ++ "\n" ++
                    "  after:  " ++ showTypeStack (tcStack bodyState)
                else
                    return ([SWhile checkedBody checkedCond pos], state)

checkStorage :: String -> Type -> Maybe [Expr] -> Position -> TypecheckState
             -> Either TypeError ([Statement], TypecheckState)
checkStorage name t count pos state = do
    when (not (tcUnsafe state) && Map.member name (tcSymbols state)) $
        Left $ TypeError pos ("redeclaration of " ++ name)
    let counts = fmap (map (resolveSize (tcLayouts state))) count
    n <- maybe (Right 1) (evalDeclareCount pos) counts
    when (n <= 0) $
        Left $ TypeError pos ("declare object_count must be positive, got " ++ show n)

    storage <- case t of
        TStruct struct -> do
            let bytes = n * structSize (tcLayouts state) struct
            when (bytes > toInteger (maxBound :: Int) - 7) $
                Left $ TypeError pos "invalid allocation size"
            return (SDeclare name TChar [EIntLit bytes pos] pos)
        _ -> return $ case counts of
            Nothing -> SVar name (storageType t) pos
            Just exprs -> SDeclare name (storageType t) exprs pos

    let bind = Map.insert name (TPtr t)
    return ([storage], state
        { tcSymbols = bind (tcSymbols state)
        , tcGlobalSymbols = if tcInFunction state then tcGlobalSymbols state
                            else bind (tcGlobalSymbols state)
        })

typecheckExprs :: [Expr] -> TypecheckState -> Either TypeError ([Expr], TypecheckState)
typecheckExprs [] state = return ([], state)
typecheckExprs (expr:exprs) state = do
    (checkedExpr, state1) <- typecheckExpr expr state
    (checkedRest, state2) <- typecheckExprs exprs state1
    return (checkedExpr ++ checkedRest, state2)

typecheckExpr :: Expr -> TypecheckState -> Either TypeError ([Expr], TypecheckState)
typecheckExpr expr state = do
    let resolved = resolveSize layouts expr
    case resolved of
        EIdent word pos | Just access <- fieldAccess layouts word pos -> do
            (owner, result, ops) <- first (TypeError pos) access
            case stack of
                t:rest | t == owner || tcUnsafe state -> emit ops (result:rest)
                _ -> Left $ TypeError pos (word ++ " requires " ++ showType owner)
        EStdop op pos | Just target <- stripPrefix "ptr@" op ->
            case parseTypeString (`Map.member` layouts) target of
                Nothing -> Left $ TypeError pos ("unknown type: " ++ target)
                Just t -> case stack of
                    _:rest -> emit [EStdop (showType (storageType (TPtr t))) pos] (TPtr t:rest)
                    [] -> Left $ TypeError pos (op ++ " pointer cast requires value on stack")
        EStdop "!!" pos | tcUnsafe state, _:TPtr t:rest <- stack -> do
            (store, types) <- typecheckStore pos (t:TPtr t:rest)
            emit [EStdop store pos] types
        EStdop op pos
            | op == "+" || op == "-" -> case stack of
                TInt64 : ptr@(TPtr (TStruct name)) : rest ->
                    scaled pos op name [] ptr rest
                ptr@(TPtr (TStruct name)) : TInt64 : rest ->
                    scaled pos op name [EStdop "swap" pos] ptr rest
                _ -> standard op pos
            | otherwise -> standard op pos
        EIdent name pos -> do
            types <- checkIdentifier state name pos
            emit [resolved] types
        EIntLit _ _ -> emit [resolved] (TInt64:stack)
        EFloatLit _ _ -> emit [resolved] (TFloat64:stack)
        ECharLit _ _ -> emit [resolved] (TChar:stack)
        EStringLit _ _ -> emit [resolved] (TPtr TChar:stack)
  where
    layouts = tcLayouts state
    stack = tcStack state
    emit ops types = Right (ops, state { tcStack = types })
    scaled pos op name prefix ptr rest =
        emit (prefix ++ [EIntLit (structSize layouts name) pos, EStdop "*" pos, EStdop op pos]) (ptr:rest)
    standard op pos = case typecheckStdop op pos stack of
        Right (checked, types) -> emit [EStdop checked pos] types
        Left _ | tcUnsafe state && op `notElem` ["??", "!!"] -> emit [expr] stack
        Left err -> Left err

checkIdentifier :: TypecheckState -> String -> Position -> Either TypeError TypeStack
checkIdentifier state name pos =
    case Map.lookup name (tcSymbols state) <|> Map.lookup name (tcGlobalSymbols state) of
        Just t -> Right (t:stack)
        Nothing -> case Map.lookup name (tcFunctions state) of
            Just (TypeSig inputs outputs) -> do
                let n = length inputs
                    (top, rest) = splitAt n stack
                    args = reverse top
                when (not (tcUnsafe state) && length top < n) $
                    Left $ TypeError pos $
                        "function " ++ name ++ " requires " ++ show n ++
                        " arguments but stack only has " ++ show (length stack)
                when (not (tcUnsafe state) && not (and (zipWith typeCompatible inputs args))) $
                    Left $ TypeError pos $
                        "function " ++ name ++ " expects arguments " ++
                        showTypeStack inputs ++ " but got " ++ showTypeStack args
                return (outputs ++ rest)
            Nothing -> Left $ TypeError pos ("undefined symbol or function: " ++ name)
  where
    stack = tcStack state

apply_stack_effect :: Int -> [Type] -> TypeStack -> TypeStack
apply_stack_effect n outs stack = outs ++ drop n stack

typecheckStdop :: String -> Position -> TypeStack -> Either TypeError (String, TypeStack)
typecheckStdop op pos stack = case op of
    "+"  -> binaryArithmetic op pos stack
    "-"  -> binaryArithmetic op pos stack
    "*"  -> binaryArithmetic op pos stack
    "/"  -> binaryArithmetic op pos stack
    "%"  -> requireTypes pos [TInt64, TInt64] stack >> return ("%", apply_stack_effect 2 [TInt64] stack)

    "="  -> binaryComparison op pos stack
    "!=" -> binaryComparison op pos stack
    "<"  -> binaryComparison op pos stack
    "<=" -> binaryComparison op pos stack
    ">"  -> binaryComparison op pos stack
    ">=" -> binaryComparison op pos stack

    "&"  -> requireTypes pos [TInt64, TInt64] stack >> return ("&",  apply_stack_effect 2 [TInt64] stack)
    "|"  -> requireTypes pos [TInt64, TInt64] stack >> return ("|",  apply_stack_effect 2 [TInt64] stack)
    "~"  -> requireTypes pos [TInt64]         stack >> return ("~",  apply_stack_effect 1 [TInt64] stack)
    "!"  -> requireTypes pos [TInt64]         stack >> return ("!",  apply_stack_effect 1 [TInt64] stack)
    "&&" -> requireTypes pos [TInt64, TInt64] stack >> return ("&&", apply_stack_effect 2 [TInt64] stack)
    "||" -> requireTypes pos [TInt64, TInt64] stack >> return ("||", apply_stack_effect 2 [TInt64] stack)

    ">>" -> requireTypes pos [TInt64, TInt64] stack >> return (">>", apply_stack_effect 2 [TInt64] stack)
    "<<" -> requireTypes pos [TInt64, TInt64] stack >> return ("<<", apply_stack_effect 2 [TInt64] stack)

    "dup" -> case stack of
        []       -> Left $ TypeError pos "dup requires at least 1 element on stack"
        (t:rest) -> return ("dup", t : t : rest)

    "drop" -> case stack of
        []       -> Left $ TypeError pos "drop requires at least 1 element on stack"
        (_:rest) -> return ("drop", rest)

    "swap" -> case stack of
        (a:b:rest) -> return ("swap", b : a : rest)
        _          -> Left $ TypeError pos "swap requires at least 2 elements on stack"

    "over" -> case stack of
        (a:b:rest) -> return ("over", b : a : b : rest)
        _          -> Left $ TypeError pos "over requires at least 2 elements on stack"

    "reach" -> case stack of
        (a:b:c:rest) -> return ("reach", c : a : b : rest)
        _            -> Left $ TypeError pos "reach requires at least 3 elements on stack"


    "??" -> typecheckDeref pos stack
    "!!" -> typecheckStore pos stack

    "print" -> requireTypes pos [TInt64] stack >> return ("print", apply_stack_effect 1 [] stack)

    "int64" -> case stack of
        (TFloat64:rest) -> return ("ftoi", TInt64 : rest)
        (_:rest)        -> return ("int64", TInt64 : rest)
        []              -> Left $ TypeError pos "int64 cast requires value on stack"

    "float64" -> case stack of
        (TInt64:rest)   -> return ("float64", TFloat64 : rest)
        (TFloat64:rest) -> return ("float64-id", TFloat64 : rest)
        _               -> Left $ TypeError pos "float64 cast requires int64 on stack"

    "char" -> case stack of
        (TInt64:rest) -> return ("char", TChar : rest)
        (TChar:rest)  -> return ("char", TChar : rest)
        _             -> Left $ TypeError pos "char cast requires int64 on stack"
 
    _ | Just n <- syscallArity op -> do
            requireTypes pos (replicate n TAny ++ [TInt64]) stack
            return (op, apply_stack_effect (n + 1) [TInt64] stack)

    "argc" -> requireTypes pos [] stack >> return ("argc", apply_stack_effect 0 [TInt64] stack)
    "argv" -> requireTypes pos [] stack >> return ("argv", apply_stack_effect 0 [TPtr (TPtr TChar)] stack)
    "envp" -> requireTypes pos [] stack >> return ("envp", apply_stack_effect 0 [TPtr (TPtr TChar)] stack)

    _ -> Left $ TypeError pos $ "unknown stdop: " ++ op

syscallArity :: String -> Maybe Int
syscallArity op = lookup op [("__syscall" ++ show n ++ "__", n) | n <- [0..6]]

typecheckDeref :: Position -> TypeStack -> Either TypeError (String, TypeStack)
typecheckDeref pos stack = case stack of
    (TPtr TAny  : _) -> Left $ TypeError pos "cannot dereference ptr@any (cast to a concrete ptr@T first)"
    (TPtr t : rest) ->
        case t of
            TStruct name -> Left $ TypeError pos ("cannot load whole struct " ++ name)
            TInt64       -> return ("int64*",   TInt64   : rest)
            TFloat64     -> return ("float64*", TFloat64 : rest)
            TChar        -> return ("char*",    TChar    : rest)
            TAny         -> Left $ TypeError pos "cannot dereference ptr@any"
            TPtr inner   -> return ("ptr*",     TPtr inner : rest)

    _ -> Left $ TypeError pos "?? requires ptr@T on stack"

typecheckStore :: Position -> TypeStack -> Either TypeError (String, TypeStack)
typecheckStore pos stack = case stack of
    (val : TPtr t : rest) -> case t of
        TStruct name -> Left $ TypeError pos ("cannot store whole struct " ++ name)
        TAny -> Left $ TypeError pos "cannot store through ptr@any (cast ptr to ptr@T first)"
        _ | t /= val && val /= TAny -> Left $ TypeError pos $
            "store type mismatch: expected " ++ showType (TPtr t) ++
            " but value is " ++ showType val
        TInt64   -> return ("int64&", rest)
        TFloat64 -> return ("float64&", rest)
        TChar    -> return ("char&", rest)
        TPtr _   -> return ("ptr&", rest)
    _ -> Left $ TypeError pos "!! requires (value, ptr@value_type) on stack"

parsePtrCast :: String -> Maybe Type
parsePtrCast op = stripPrefix "ptr@" op >>= parseTypeString (const False)

binaryArithmetic :: String -> Position -> TypeStack -> Either TypeError (String, TypeStack)
binaryArithmetic op pos stack = case stack of
    (TFloat64:TFloat64:rest) -> return ("f" ++ op, TFloat64 : rest)
    (TInt64:TInt64:rest)     -> return (op, TInt64 : rest)

    (TInt64:TChar:rest) | op == "+" || op == "-" -> return (op, TChar : rest)
    (TChar:TInt64:rest) | op == "+" || op == "-" -> return (op, TChar : rest)

    (TChar:TChar:rest) | op == "+" || op == "-" -> return (op, TChar : rest) 

    (TInt64 : TPtr t : rest) | op == "+" || op == "-" -> do
        n <- case sizeofType t of
            Just n  -> Right n
            Nothing -> Left $ TypeError pos ("cannot do pointer arithmetic on ptr@" ++ showType t)

        return ("p" ++ op ++ show n, TPtr t : rest)

    (TPtr t : TInt64 : rest) | op == "+" -> do
        n <- case sizeofType t of
            Just n  -> Right n
            Nothing -> Left $ TypeError pos ("cannot do pointer arithmetic on ptr@" ++ showType t)

        return ("rp+" ++ show n, TPtr t : rest)

    (TPtr t : TInt64 : rest) | op == "-" -> do
        n <- case sizeofType t of
            Just n  -> Right n
            Nothing -> Left $ TypeError pos ("cannot do pointer arithmetic on ptr@" ++ showType t)

        return ("rp-" ++ show n, TPtr t : rest)

    (TPtr _ : TPtr _ : rest) | op == "-" -> return (op, TInt64 : rest)

    (t1:t2:_) -> Left $ TypeError pos $
        "arithmetic operator " ++ op ++ " type mismatch, got " ++ show t2 ++ " and " ++ show t1
    _ -> Left $ TypeError pos $
        "arithmetic operator " ++ op ++ " requires at least 2 elements on stack"

binaryComparison :: String -> Position -> TypeStack -> Either TypeError (String, TypeStack)
binaryComparison op pos stack = case stack of
    (TFloat64:TFloat64:rest) -> return ("f" ++ op, TInt64 : rest)
    (TInt64:TInt64:rest)     -> return (op, TInt64 : rest)
    (TChar:TChar:rest)       -> return (op, TInt64 : rest)
    (TChar:TInt64:rest)      -> return (op, TInt64 : rest)
    (TInt64:TChar:rest)      -> return (op, TInt64 : rest)

    (TPtr t1 : TPtr t2 : rest) ->
        if t1 == t2 || t1 == TAny || t2 == TAny
            then return (op, TInt64 : rest)
            else Left $ TypeError pos "pointer comparison requires same ptr@T types"

    (t1:t2:_) -> Left $ TypeError pos $
        "comparison operator " ++ op ++ " type mismatch, got " ++ show t2 ++ " and " ++ show t1
    _ -> Left $ TypeError pos $
        "comparison operator " ++ op ++ " requires at least 2 elements on stack"

requireTypes :: Position -> [Type] -> TypeStack -> Either TypeError ()
requireTypes pos inputs stack = do
    let stackLen = length stack
        inputLen = length inputs

    if stackLen < inputLen
        then Left $ TypeError pos $
            "operation requires " ++ show inputLen ++
            " arguments but stack only has " ++ show stackLen
        else do
            let (topTypes, _) = splitAt inputLen stack
            if not (typesMatch inputs topTypes)
                then Left $ TypeError pos $
                    "type mismatch: expected " ++ showTypeStack inputs ++
                    " but got " ++ showTypeStack topTypes
                else return ()
  where
    typesMatch expected actual = and (zipWith typeCompatible expected actual)

showTypeStack :: [Type] -> String
showTypeStack [] = "[]"
showTypeStack types = "[" ++ intercalate ", " (map showType types) ++ "]"

typeCompatible :: Type -> Type -> Bool
typeCompatible expected actual =
    case (expected, actual) of
        (TAny, _) -> True
        (_, TAny) -> True

        (TPtr a, TPtr b) -> typeCompatible a b

        _ -> expected == actual

evalDeclareCount :: Position -> [Expr] -> Either TypeError Integer
evalDeclareCount stmtPos exprs = do
    toks <- mapM (exprToCountToken stmtPos) exprs
    case Eval.evalTokensToInt64 toks of
        Left msg -> Left $ TypeError stmtPos ("invalid declare object_count expression: " ++ msg)
        Right (Token tt _ _) ->
            case tt of
                TokIntLit n -> Right n
                _ -> Left $ TypeError stmtPos "declare object_count did not evaluate to int64"

exprToCountToken :: Position -> Expr -> Either TypeError Token
exprToCountToken stmtPos e =
    case e of
        EIntLit n pos   -> Right (Token (TokIntLit n) pos "")
        EStdop op pos   -> Right (Token (TokStdop op) pos op)

        EFloatLit _ pos  -> Left $ TypeError pos "declare object_count cannot use float literals"
        ECharLit _ pos   -> Left $ TypeError pos "declare object_count cannot use char literals"
        EStringLit _ pos -> Left $ TypeError pos "declare object_count cannot use string literals"

        EIdent name pos  -> Left $ TypeError pos ("declare object_count referencing identifier is not implemented: " ++ name)
