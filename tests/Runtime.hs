module Main where

import Control.Monad (forM_, unless)
import Data.Int (Int64)
import qualified GuestMemory as M
import Interpreter
import Lexer (lexer)
import Parser
import Typecheck (typecheckProgram)

frontend :: String -> IO Program
frontend source = do
    toks <- lexer "runtime.sbpl" source >>= either fail pure
    program <- either fail pure (parseProgram "runtime.sbpl" toks)
    either (fail . show) pure (typecheckProgram program)

run :: Program -> Evaluation ExecutionResult
run = evaluateProgram defaultLimits [] []

expect :: [Int64] -> Evaluation ExecutionResult -> IO ()
expect values (Done result) | finalStack result == values = return ()
expect _ (Failed err) = fail (show err)
expect _ _ = fail "unexpected request or final stack"

checkArity :: Int -> IO ()
checkArity n = do
    let args = take n [11..] :: [Int64]
        name = "__syscall" ++ show n ++ "__"
    program <- frontend (unwords (["77","888"] ++ map show args ++ [name]))
    case reverse (progMain program) of
        SExpr (EStdop op _) : _ -> unless (op == name) (fail op)
        _ -> fail "missing syscall"
    case run program of
        Ask (Syscall 888 actual mem) resume -> do
            unless (actual == args) (fail "wrong argument order")
            expect [123,77] (resume (123,mem))
        _ -> fail "missing syscall request"

main :: IO ()
main = do
    forM_ [0..6] checkArity
    program <- frontend $ unlines
        [ "var stamp int64"
        , "201 stamp __syscall1__ stamp ??"
        , "declare delay int64 2"
        , "delay 1 !! delay 1 + 250 !!"
        , "35 delay 0 __syscall2__"
        ]
    case run program of
        Ask (Syscall 201 [p] mem) resume | Just m <- M.store mem p 8 1234 ->
            case resume (1234,m) of
                Ask (Syscall 35 [ts,0] next) finish
                    | M.load next ts 8 == Just 1 && M.load next (ts+8) 8 == Just 250 ->
                        expect [0,1234,1234] (finish (0,next))
                _ -> fail "invalid sleep request"
        _ -> fail "invalid time request"
