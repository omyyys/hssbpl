module Main where

import Interpreter
import Lexer (Position(..), lexer)
import Parser (parseProgram)
import Typecheck (typecheckProgram)
import Control.Monad (unless)

check :: String -> Limits -> String -> Either RuntimeError ExecutionResult -> IO ()
check name limits source expected = do
    tokens <- lexer name source >>= either fail pure
    program <- either fail pure (parseProgram name tokens)
    checked <- either (fail . show) pure (typecheckProgram program)
    let actual = interpretProgramWithLimits limits checked
    unless (actual == expected) $
        fail (name ++ " expected " ++ show expected ++ ", got " ++ show actual)

main :: IO ()
main = do
    check "loop" (Limits 8 1) "while 1 do end" $
        Left (RuntimeError (Position "loop" 1 1) StepLimitExceeded)
    check "condition" (Limits 2 1) "if 1 dup then end" $
        Left (RuntimeError (Position "condition" 1 6) StepLimitExceeded)
    check "empty" (Limits 1 1) "1 while do end" $
        Left (RuntimeError (Position "empty" 1 3) StepLimitExceeded)
    check "depth" (Limits 100 3) "func recur : in\n    recur\nend\nrecur" $
        Left (RuntimeError (Position "depth" 2 5) CallDepthExceeded)
    check "shared" (Limits 4 1) "func f : in\n    1 drop\nend\nf f" $
        Left (RuntimeError (Position "shared" 2 5) StepLimitExceeded)
    check "shallow" (Limits 20000 1) (unlines
        [ "func dec int64 : int64 in"
        , "    1 -"
        , "    if dup 2 < then return end"
        , "end"
        , "1000 while dup do dec end print"
        ]) $ Right (ExecutionResult [] "0\n")
