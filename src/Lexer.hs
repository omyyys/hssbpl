module Lexer
    ( Token(..)
    , TokenType(..)
    , Position(..)
    , lexer
    , showToken
    , showTokens
    ) where

import qualified Data.Text as Text
import qualified Data.Text.Encoding as UTF8
import qualified Data.ByteString.Char8 as Bytes
import Data.Char (isDigit, isAlpha, isAlphaNum, ord, digitToInt, isHexDigit, chr)
import Numeric (showHex)
import Data.List (isPrefixOf)
import Control.Monad (filterM)
import System.Environment (getExecutablePath)
import System.FilePath (takeDirectory, (</>))
import System.Directory (doesFileExist, canonicalizePath)
import qualified Data.Set as Set

data Position = Position
    { posFile :: String
    , posLine :: Int
    , posCol  :: Int
    } deriving (Eq, Ord)

instance Show Position where
    show (Position file line col) = file ++ ":" ++ show line ++ ":" ++ show col

data Token = Token
    { tokenType :: TokenType
    , tokenPos  :: Position
    , tokenRaw  :: String
    } deriving (Eq, Show)

data TokenType
    = TokIntLit Integer
    | TokFloatLit Double
    | TokStringLit String
    | TokCharLit Char

    | TokDefine
    | TokFunc
    | TokStruct
    | TokReturn
    | TokIn
    | TokEnd
    | TokLet
    | TokVar
    | TokIf
    | TokThen
    | TokElif
    | TokElse
    | TokWhile
    | TokDo
    | TokInclude
    | TokDeclare

    | TokStdop String
    | TokIdent String

    | TokAt
    | TokColon
    | TokEOL
    | TokEOF
    deriving (Eq, Show)

data LexerState = LexerState
    { lsInput    :: String
    , lsPos      :: Position
    , lsTokens   :: [Token]
    , lsIncluded :: Set.Set FilePath
    , lsPosStack :: [Position] -- positions to restore after includes
    , lsDefines  :: [(String, String)]
    } deriving (Show)

includeEOF :: Char
includeEOF = '\x00'

newtype Lexer a = Lexer { runLexer :: LexerState -> IO (Either String (a, LexerState)) }

instance Functor Lexer where
    fmap f (Lexer g) = Lexer $ \s -> do
        result <- g s
        return $ case result of
            Left err -> Left err
            Right (a, s') -> Right (f a, s')

instance Applicative Lexer where
    pure a = Lexer $ \s -> return $ Right (a, s)
    (Lexer f) <*> (Lexer g) = Lexer $ \s -> do
        resultF <- f s
        case resultF of
            Left err -> return $ Left err
            Right (fab, s') -> do
                resultG <- g s'
                return $ case resultG of
                    Left err -> Left err
                    Right (a, s'') -> Right (fab a, s'')

instance Monad Lexer where
    return = pure
    (Lexer f) >>= k = Lexer $ \s -> do
        resultF <- f s
        case resultF of
            Left err -> return $ Left err
            Right (a, s') -> runLexer (k a) s'

initialState :: String -> String -> LexerState
initialState filename input = LexerState
    { lsInput    = input
    , lsPos      = Position filename 1 1
    , lsTokens   = []
    , lsIncluded = Set.singleton filename
    , lsPosStack = []
    , lsDefines  = []
    }

lexer :: String -> String -> IO (Either String [Token])
lexer filename input = do
    canonical <- canonicalizePath filename
    let initial = (initialState filename input) { lsIncluded = Set.singleton canonical }
    result <- runLexer lexAll initial
    return $ case result of
        Left err -> Left err
        Right (tokens, _) -> Right (reverse tokens)

lexAll :: Lexer [Token]
lexAll = do
    skipWhitespaceAndComments
    state <- getLexerState
    case lsInput state of
        [] -> do
            tok <- makeToken TokEOF ""
            addToken tok
            getTokens

        (c:_) | c == includeEOF -> do
            case lsPosStack state of
                (savedPos:rest) -> do
                    putLexerState $ state
                        { lsInput = tail (lsInput state)   -- skip the marker
                        , lsPos = savedPos
                        , lsPosStack = rest
                        }
                    lexAll
                [] ->
                    lexerError "internal error: includeEOF marker without saved position"

        _ -> do
            lexToken (takeDirectory (posFile (lsPos state)))
            lexAll

lexToken :: String -> Lexer ()
lexToken baseDir = do
    state <- getLexerState
    case lsInput state of
        [] -> return ()

        ('"':_)  -> lexStringLiteral
        ('\'':_) -> lexCharLiteral

        ('@':_) -> do
            tok <- makeToken TokAt "@"
            addToken tok
            advance 1

        (':':_) -> do
            tok <- makeToken TokColon ":"
            addToken tok
            advance 1

        ('\n':_) -> do
            tok <- makeToken TokEOL "\\n"
            addToken tok
            advance 1

        ('-':c:_) | isDigit c -> lexNumber
        (c:_) | isDigit c     -> lexNumber
        (c:_) | isIdentStart c -> lexWordOrPreprocess baseDir
        (c:_) | isSymbolChar c -> lexSymbol
        (c:_) -> lexerError $ "unexpected character " ++ [c]

isSymbolChar :: Char -> Bool
isSymbolChar c = c `elem` "+-*/%=!<>&|?~"

lexSymbol :: Lexer ()
lexSymbol = do
    state <- getLexerState
    let input = lsInput state
    let op = case input of
            ('!':'!':_) -> "!!"
            ('?':'?':_) -> "??"
            ('!':'=':_) -> "!="
            ('<':'=':_) -> "<="
            ('>':'=':_) -> ">="
            ('&':'&':_) -> "&&"
            ('|':'|':_) -> "||"
            ('>':'>':_) -> ">>"
            ('<':'<':_) -> "<<"
            (c:_) | isSymbolChar c -> [c]
            _ -> ""

    if null op
        then lexerError "internal error: lexSymbol called on non-symbol"
        else do
            tok <- makeToken (TokStdop op) op
            addToken tok
            advance (length op)

isIdentStart :: Char -> Bool
isIdentStart c = isAlpha c || c == '_'

isIdentCont :: Char -> Bool
isIdentCont c = isAlphaNum c || c `elem` "_&?!$()@.+-/*"

lexWordOrPreprocess :: String -> Lexer ()
lexWordOrPreprocess baseDir = do
    startPos <- getCurrentPos
    word <- takeWhile1 isIdentCont

    if word == "include" then processInclude baseDir
    else if word == "define" then processDefine
    else do
        state <- getLexerState
        case lookup word (lsDefines state) of
            Just replacement -> do
                putLexerState $ state { lsInput = replacement ++ lsInput state }
            Nothing -> do
                tok <- classifyWordAt startPos word
                addToken tok

resolveInclude :: FilePath -> FilePath -> IO (Maybe FilePath)
resolveInclude baseDir includePath = do
    let primary = if null baseDir then includePath else baseDir </> includePath
    executable <- getExecutablePath
    let candidates = [primary, takeDirectory executable </> "std" </> includePath]
    existing <- filterM doesFileExist candidates
    return $ case existing of
        (p:_) -> Just p
        []    -> Nothing

processInclude :: String -> Lexer ()
processInclude baseDir = do
    skipWhitespaceAndComments
    state <- getLexerState

    case lsInput state of
        ('"':_) -> do
            advance 1
            includePath <- takeUntilChar '"'
            advance 1
            skipToEOL

            mPath <- liftIO $ resolveInclude baseDir includePath
            fullPath <- case mPath of
                Nothing -> lexerError $ "include file not found: " ++ includePath
                Just p  -> liftIO $ canonicalizePath p

            st <- getLexerState
            if Set.member fullPath (lsIncluded st) then return ()
            else do
                content <- liftIO $ readFile fullPath

                let savedPos = lsPos st
                let newPosStack = savedPos : lsPosStack st

                putLexerState st
                    { lsIncluded = Set.insert fullPath (lsIncluded st)
                    , lsInput    = content ++ [includeEOF] ++ lsInput st
                    , lsPos      = Position fullPath 1 1
                    , lsPosStack = newPosStack
                    }

        _ -> lexerError "expected string literal after 'include'"

processDefine :: Lexer ()
processDefine = do
    skipWhitespaceAndComments
    state <- getLexerState

    case lsInput state of
        (c:_) | isIdentStart c -> do
            macroName <- takeWhile1 isIdentCont
            skipWhitespaceAndComments

            replacement <- takeUntilEOL
            st <- getLexerState
            putLexerState $ st { lsDefines = (macroName, replacement) : lsDefines st }

        _ -> lexerError "expected identifier after 'define'"

takeUntilEOL :: Lexer String
takeUntilEOL = do
    state <- getLexerState
    let (taken, rest) = span (/= '\n') (lsInput state)
    advance (length taken)
    case rest of
        ('\n':_) -> advance 1
        _ -> return ()
    return taken

liftIO :: IO a -> Lexer a
liftIO action = Lexer $ \s -> do
    result <- action
    return $ Right (result, s)

takeUntilChar :: Char -> Lexer String
takeUntilChar endChar = do
    state <- getLexerState
    let (taken, _) = span (/= endChar) (lsInput state)
    advance (length taken)
    return taken

skipToEOL :: Lexer ()
skipToEOL = do
    state <- getLexerState
    case lsInput state of
        [] -> return ()
        ('\n':_) -> advance 1
        _ -> advance 1 >> skipToEOL

classifyWordAt :: Position -> String -> Lexer Token
classifyWordAt startPos word = makeTokenAt startPos tokType word
  where
    tokType = case word of
        "func"    -> TokFunc
        "struct"  -> TokStruct
        "return"  -> TokReturn
        "in"      -> TokIn
        "end"     -> TokEnd
        "let"     -> TokLet
        "var"     -> TokVar
        "if"      -> TokIf
        "then"    -> TokThen
        "elif"    -> TokElif
        "else"    -> TokElse
        "while"   -> TokWhile
        "do"      -> TokDo
        "declare" -> TokDeclare
        _ -> if isStdop word
             then TokStdop word
             else TokIdent word

isStdop :: String -> Bool
isStdop word = word `elem` wordStdops || any (`isPrefixOf` word) ["ptr@", "sizeof@"]

wordStdops :: [String]
wordStdops =
    [ "+", "-", "*", "/", "%"
    , "=", "!=", "<", ">", "<=", ">="
    , "&", "|", "~", "!", "&&", "||"
    , ">>", "<<"
    , "??", "!!"
    , "dup", "drop", "swap", "over", "reach"
    , "int64", "float64", "char"
    , "print"
    , "__syscall0__", "__syscall1__", "__syscall2__", "__syscall3__"
    , "__syscall4__", "__syscall5__", "__syscall6__"
    , "argc", "argv", "envp"
    ]

lexNumber :: Lexer ()
lexNumber = do
    state <- getLexerState
    let input = lsInput state

    let (sign, rest1) = case input of
            ('-':r) -> ("-", r)
            _       -> ("", input)

    let (intPart, rest2) = span isDigit rest1

    let (hasDot, fracPart, rest3) =
            case rest2 of
                ('.':c:rs) | isDigit c ->
                    let (frac, rs') = span isDigit (c:rs)
                    in (True, frac, rs')
                ('.':_) ->
                    errorLex "invalid float literal: expected digit after decimal point"
                _ ->
                    (False, "", rest2)

    let (hasExp, expStr, rest4) =
            case rest3 of
                (e:rs) | e == 'e' || e == 'E' ->
                    case rs of
                        ('+':ds) ->
                            let (dsDigits, rs') = span isDigit ds
                            in if null dsDigits
                                  then errorLex "invalid float literal: expected digits after exponent sign"
                                  else (True, 'e' : '+' : dsDigits, rs')
                        ('-':ds) ->
                            let (dsDigits, rs') = span isDigit ds
                            in if null dsDigits
                                  then errorLex "invalid float literal: expected digits after exponent sign"
                                  else (True, 'e' : '-' : dsDigits, rs')
                        ds ->
                            let (dsDigits, rs') = span isDigit ds
                            in if null dsDigits
                                  then errorLex "invalid float literal: expected digits after exponent"
                                  else (True, 'e' : dsDigits, rs')
                _ -> (False, "", rest3)

    let numStrBase =
            sign ++ intPart ++ (if hasDot then "." ++ fracPart else "")

    let numStr =
            numStrBase ++ (if hasExp then expStr else "")

    if hasDot || hasExp
        then do
            let value = read numStr :: Double
            tok <- makeToken (TokFloatLit value) numStr
            addToken tok
            advance (length numStr)
        else do
            let value = read numStr :: Integer
            tok <- makeToken (TokIntLit value) numStr
            addToken tok
            advance (length numStr)

  where
    errorLex :: String -> a
    errorLex = error

lexStringLiteral :: Lexer ()
lexStringLiteral = do
    startPos <- getCurrentPos
    advance 1
    result <- lexStringContents []
    case result of
        Left err -> lexerError err
        Right str -> do
            state <- getLexerState
            case lsInput state of
                ('"':_) -> do
                    tok <- makeTokenAt startPos
                        (TokStringLit str)
                        ("\"" ++ escapeStringForDisplay str ++ "\"")
                    addToken tok
                    advance 1
                [] -> lexerErrorAt startPos "unterminated string literal (missing closing '\"')"
                _ -> lexerError "internal error in string lexing"

lexCharLiteral :: Lexer ()
lexCharLiteral = do
    startPos <- getCurrentPos
    advance 1
    state <- getLexerState
    case lsInput state of
        [] -> lexerErrorAt startPos "unterminated character literal (missing closing '\'')"

        ('\\':c:_) -> case c of
            'n'  -> lexCharHelper startPos '\n' "\\n"
            't'  -> lexCharHelper startPos '\t' "\\t"
            'r'  -> lexCharHelper startPos '\r' "\\r"
            '\\' -> lexCharHelper startPos '\\' "\\\\"
            '\'' -> lexCharHelper startPos '\'' "\\'"
            '0'  -> lexCharHelper startPos '\0' "\\0"
            _    -> lexerError $ "invalid escape sequence '\\" ++ [c] ++ "' in character literal"

        (c:'\'':_) -> do
            tok <- makeTokenAt startPos (TokCharLit c) ("\'" ++ [c] ++ "\'")
            addToken tok
            advance 2

        (c:[]) ->
            lexerErrorAt startPos "unterminated character literal (missing closing '\'')"

        (c:rest) ->
            lexerError $
                "character literal must contain exactly one character (found '" ++ [c] ++
                "' followed by '" ++ take 1 rest ++ "')"
  where
    lexCharHelper :: Position -> Char -> String -> Lexer ()
    lexCharHelper startPos ch rawChars = do
        advance 2

        state <- getLexerState
        case lsInput state of
            ('\'':_) -> do
                tok <- makeTokenAt startPos (TokCharLit ch) ("\'" ++ rawChars ++ "\'")
                addToken tok
                advance 1
            [] ->
                lexerErrorAt startPos "unterminated character literal (missing closing '\'')"
            _ ->
                lexerError "expected closing '\'' after character escape sequence"

lexStringContents :: String -> Lexer (Either String String)
lexStringContents acc = do
    state <- getLexerState
    case lsInput state of
        [] -> return $ Right (reverse acc)
        ('"':_) -> return $ Right (reverse acc)

        ('\\':c:_) -> case c of
            'n'  -> escapeHelper '\n'
            't'  -> escapeHelper '\t'
            'r'  -> escapeHelper '\r'
            '\\' -> escapeHelper '\\'
            '"'  -> escapeHelper '"'
            '0'  -> escapeHelper '\0'

            'x'  -> lexHexEscape

            _    -> return $ Left $ "invalid escape sequence '\\" ++ [c] ++ "' in string literal"

        ('\\':[]) -> return $ Left "incomplete escape sequence at end of string"
        ('\n':_)  -> return $ Left "unterminated string literal (newline in string)"

        (c:_) -> do
            advance 1
            let bytes = Bytes.unpack (UTF8.encodeUtf8 (Text.singleton c))
            lexStringContents (reverse bytes ++ acc)
  where
    escapeHelper :: Char -> Lexer (Either String String)
    escapeHelper ch = do
        advance 2
        lexStringContents (ch:acc)

    lexHexEscape :: Lexer (Either String String)
    lexHexEscape = do
        state <- getLexerState
        case lsInput state of
            ('\\':'x':h1:h2:_)
                | isHexDigit h1 && isHexDigit h2 -> do
                    let v  = digitToInt h1 * 16 + digitToInt h2
                        ch = chr v
                    advance 4
                    lexStringContents (ch:acc)

                | otherwise ->
                    return $ Left $ "invalid hex escape sequence '\\x" ++ [h1,h2] ++ "' in string literal (expected two hex digits)"

            ('\\':'x':_) ->
                return $ Left "incomplete hex escape sequence in string literal (expected \\xHH)"

            _ ->
                return $ Left "internal: lexHexEscape called at non-\\x position"

escapeStringForDisplay :: String -> String
escapeStringForDisplay = concatMap escapeChar
  where
    escapeChar '\n' = "\\n"
    escapeChar '\t' = "\\t"
    escapeChar '\r' = "\\r"
    escapeChar '\\' = "\\\\"
    escapeChar '"'  = "\\\""
    escapeChar '\0' = "\\0"
    escapeChar c
      | ord c < 0x20 || ord c == 0x7f =
          let h = showHex (ord c) ""
              hh = if length h == 1 then '0':h else h
          in  "\\x" ++ hh
      | otherwise = [c]

skipWhitespaceAndComments :: Lexer ()
skipWhitespaceAndComments = do
    state <- getLexerState
    case lsInput state of
        [] -> return ()
        (';':_) -> skipLineComment >> skipWhitespaceAndComments
        (c:_) | c `elem` " \t\r" -> advance 1 >> skipWhitespaceAndComments
        (c:_) | c == includeEOF -> return ()   -- let lexAll handle marker
        _ -> return ()

skipLineComment :: Lexer ()
skipLineComment = do
    state <- getLexerState
    case lsInput state of
        [] -> return ()
        ('\n':_) -> return ()
        _ -> advance 1 >> skipLineComment

takeWhile1 :: (Char -> Bool) -> Lexer String
takeWhile1 pred = do
    state <- getLexerState
    let (taken, _) = span pred (lsInput state)
    if null taken
        then lexerError "expected at least one character (internal lexer error)"
        else do
            advance (length taken)
            return taken

advance :: Int -> Lexer ()
advance n = do
    state <- getLexerState
    let (consumed, rest) = splitAt n (lsInput state)
    let newPos = foldl updatePos (lsPos state) consumed
    putLexerState $ state { lsInput = rest, lsPos = newPos }
  where
    updatePos (Position file line _col) '\n' = Position file (line + 1) 1
    updatePos (Position file line col) _    = Position file line (col + 1)

makeTokenAt :: Position -> TokenType -> String -> Lexer Token
makeTokenAt pos tokType raw =
    return $ Token tokType pos raw

makeToken :: TokenType -> String -> Lexer Token
makeToken tokType raw = do
    state <- getLexerState
    return $ Token tokType (lsPos state) raw

addToken :: Token -> Lexer ()
addToken tok = do
    state <- getLexerState
    putLexerState $ state { lsTokens = tok : lsTokens state }

getTokens :: Lexer [Token]
getTokens = do
    state <- getLexerState
    return (lsTokens state)

getCurrentPos :: Lexer Position
getCurrentPos = do
    state <- getLexerState
    return (lsPos state)

getLexerState :: Lexer LexerState
getLexerState = Lexer $ \s -> return $ Right (s, s)

putLexerState :: LexerState -> Lexer ()
putLexerState s = Lexer $ \_ -> return $ Right ((), s)

lexerError :: String -> Lexer a
lexerError msg = do
    pos <- getCurrentPos
    lexerErrorAt pos msg

lexerErrorAt :: Position -> String -> Lexer a
lexerErrorAt pos msg = Lexer $ \_ -> return $ Left $ formatError pos msg

formatError :: Position -> String -> String
formatError pos msg = show pos ++ ": error: " ++ msg

showToken :: Token -> String
showToken (Token tokType pos raw) =
    show pos ++ ": " ++ show tokType ++ " (raw: \"" ++ raw ++ "\")"

showTokens :: [Token] -> String
showTokens = unlines . map showToken
