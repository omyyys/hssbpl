import Lexer
import Parser
import Codegen
import Interpreter
import LinuxRuntime (runGuest)
import qualified System.Posix.Env.ByteString as Env
import qualified Data.ByteString.Char8 as B
import qualified Data.Text as Text
import qualified Data.Text.Encoding as UTF8
import Typecheck

import Control.Monad (when)
import System.Exit (die, exitWith)

import System.Environment (getArgs)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe, isJust)

import System.Process (callProcess)
import System.Directory (canonicalizePath, removeFile)
import System.FilePath (dropExtension, (</>))

data Options = Options
    { opt_interpret :: Bool
    , opt_unsafe :: Bool
    , opt_run    :: Bool
    , opt_silent :: Bool
    , opt_no_asm :: Bool
    , opt_output :: Maybe FilePath
    }

default_options :: Options
default_options = Options False False False False False Nothing

parse_options :: [String] -> Either String (Options, FilePath)
parse_options = go default_options []
  where
    go o [file] [] = Right (o, file)
    go _ _ [] = Left "expected exactly one input file"
    go o files (arg:args) = case arg of
        "--interpret" -> next o { opt_interpret = True }
        "--unsafe"    -> next o { opt_unsafe = True }
        "-r"          -> next o { opt_run = True }
        "--run"       -> next o { opt_run = True }
        "-s"          -> next o { opt_silent = True }
        "--silent"    -> next o { opt_silent = True }
        "--no-asm"    -> next o { opt_no_asm = True }
        "-o"          -> output
        "--output"    -> output
        _ | "-" `isPrefixOf` arg -> Left ("unknown flag: " ++ arg)
          | otherwise -> go o (arg:files) args
      where
        next opts = go opts files args
        output
            | isJust (opt_output o) = Left "output filename specified more than once"
            | otherwise = case args of
                path:rest | not (null path || "-" `isPrefixOf` path) ->
                    go o { opt_output = Just path } files rest
                _ -> Left (arg ++ " requires an output filename")

log_msg :: Options -> String -> IO ()
log_msg opts msg =
    if opt_silent opts then pure () else putStrLn msg

main :: IO ()
main = do
    args <- getArgs
    let (options, rest) = break (== "--") args
        guestArgs = drop 1 rest
    (opts, filename) <- either (die . ("hssbpl: " ++)) pure (parse_options options)
    when (not (opt_interpret opts) && not (null rest)) $
        die "hssbpl: guest arguments require --interpret"
    when (opt_interpret opts && (opt_unsafe opts || opt_run opts)) $
        die "hssbpl: --interpret cannot be combined with --run (-r) or --unsafe"
    when (opt_interpret opts && isJust (opt_output opts)) $
        die "hssbpl: --interpret cannot be combined with --output (-o)"

    source <- readFile filename
    tokens <- lexer filename source

    prog <- case tokens of
        Left e  -> error e
        Right p -> pure p

    parsed_prog <- case parseProgram filename prog of
        Left e  -> error e
        Right p -> pure p

    checked_prog <-
        if opt_unsafe opts
        then either (error . show) pure (lowerUnsafe parsed_prog)
        else do
            log_msg opts $ "hssbpl: " ++ filename ++ ": checking types"
            case typecheckProgram parsed_prog of
                Left e  -> error (show e)
                Right p -> pure p

    if opt_interpret opts
        then do
            log_msg opts $ "hssbpl: " ++ filename ++ ": running in interpreter mode"
            vars <- Env.getEnvironment
            let argv = map (UTF8.encodeUtf8 . Text.pack) (filename:guestArgs)
                envp = [k <> B.pack "=" <> v | (k,v) <- vars]
            runGuest (evaluateProgram defaultLimits argv envp checked_prog) >>= exitWith
        else compile opts filename checked_prog

compile :: Options -> FilePath -> Program -> IO ()
compile opts filename checked_prog = do
    log_msg opts $ "hssbpl: " ++ filename ++ ": generating NASM"

    let nasm_code = generateNASMx86_64 checked_prog
        exe_file  = fromMaybe (dropExtension filename) (opt_output opts)
        asm_file  = exe_file ++ ".asm"
        obj_file  = exe_file ++ ".o"

    source <- canonicalizePath filename
    outputs <- mapM canonicalizePath [exe_file, asm_file, obj_file]
    when (source `elem` outputs) $
        die "hssbpl: output would overwrite the input file"
    writeFile asm_file nasm_code

    callProcess "nasm" ["-felf64", "-g", "-o", obj_file, asm_file]
    callProcess "ld"   [obj_file, "-o", exe_file]

    log_msg opts $ "hssbpl: " ++ filename ++ ": compilation successful"

    removeFile obj_file
    when (opt_no_asm opts) $ removeFile asm_file
    when (opt_run opts) $ callProcess ("." </> exe_file) []
