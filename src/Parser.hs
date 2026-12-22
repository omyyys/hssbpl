module Parser
    ( Program(..)
    , ParsedProgram(..)
    , Layouts
    , storageType
    , structSize
    , fieldAccess
    , resolveSize
    , parseTypeString
    , sizeofType
    , Function(..)
    , TypeSig(..)
    , Type(..)
    , Block(..)
    , Statement(..)
    , Expr(..)
    , parseProgram
    , showProgram
    , showType
    ) where

import Lexer
import Control.Monad (foldM, when)
import Data.Graph (SCC(..), stronglyConnComp)
import Data.List (foldl', stripPrefix, tails)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

data ParsedProgram = ParsedProgram Layouts Program deriving (Eq, Show)

data Program = Program
    { progFuncs    :: [Function]
    , progMain     :: [Statement]
    } deriving (Eq, Show)

data Function = Function
    { funcName :: String
    , funcSig  :: TypeSig
    , funcBody :: Block
    , funcPos  :: Position
    } deriving (Eq, Show)

data TypeSig = TypeSig
    { sigInputs  :: [Type]
    , sigOutputs :: [Type]
    } deriving (Eq, Show)

data Type
    = TInt64
    | TFloat64
    | TChar
    | TPtr Type
    | TStruct String
    | TAny
    deriving (Eq, Show)

data Block = Block
    { blockStmts :: [Statement]
    , blockPos   :: Position
    } deriving (Eq, Show)

data Statement
    = SLet [String] Position
    | SVar String Type Position
    | SDeclare String Type [Expr] Position
    | SReturn Position
    | SIf Block (Maybe Block) [Expr] Position
    | SWhile Block [Expr] Position
    | SExpr Expr
    deriving (Eq, Show)

data Expr
    = EIntLit Integer Position
    | EFloatLit Double Position
    | EStringLit String Position
    | ECharLit Char Position
    | EStdop String Position
    | EIdent String Position
    deriving (Eq, Show)

data ParserState = ParserState
    { psTokens :: [Token]
    , psNames  :: Set.Set String
    , psPos    :: Position
    } deriving (Show)

data TopLevelItem
    = ItemFunc Function
    | ItemStruct String Position [(String, Type)]
    | ItemStmt Statement
    deriving (Show)

newtype Parser a = Parser { runParser :: ParserState -> Either String (a, ParserState) }

instance Functor Parser where
    fmap f (Parser g) = Parser $ \s -> case g s of
        Left err -> Left err
        Right (a, s') -> Right (f a, s')

instance Applicative Parser where
    pure a = Parser $ \s -> Right (a, s)
    (Parser f) <*> (Parser g) = Parser $ \s -> case f s of
        Left err -> Left err
        Right (fab, s') -> case g s' of
            Left err -> Left err
            Right (a, s'') -> Right (fab a, s'')

instance Monad Parser where
    return = pure
    (Parser f) >>= k = Parser $ \s -> case f s of
        Left err -> Left err
        Right (a, s') -> runParser (k a) s'

parseProgram :: String -> [Token] -> Either String ParsedProgram
parseProgram filename tokens = case runParser program (initialParserState tokens) of
    Left err -> Left err
    Right (prog, _) -> Right prog
  where
    initialParserState toks = ParserState
        { psTokens = toks
        , psNames = Set.fromList [name | Token TokStruct _ _ : Token (TokIdent name) _ _ : _ <- tails toks]
        , psPos = Position filename 1 1
        }

program :: Parser ParsedProgram
program = do
    skipEOLs
    items <- parseTopLevelItems
    eof
    layouts <- buildLayouts [(name, pos, fields) | ItemStruct name pos fields <- items]
    return $ ParsedProgram layouts (groupItems items)
  where
    groupItems items = Program
        { progFuncs    = [func | ItemFunc func <- items]
        , progMain     = [stmt | ItemStmt stmt <- items]
        }

parseTopLevelItems :: Parser [TopLevelItem]
parseTopLevelItems = do
    tok <- peek
    case tokenType tok of
        TokEOF -> return []
        _ -> do
            item <- parseTopLevelItem
            skipEOLs
            rest <- parseTopLevelItems
            return (item : rest)

parseTopLevelItem :: Parser TopLevelItem
parseTopLevelItem = do
    tok <- peek
    case tokenType tok of
        TokStruct  -> parseStruct
        TokFunc    -> ItemFunc <$> parseFunction
        _          -> ItemStmt <$> parseStatement

parseUntilEOL :: Parser [Expr]
parseUntilEOL = do
    tok <- peek
    case tokenType tok of
        TokEOL -> return []
        TokEOF -> return []
        _      -> do
            expr <- parseExpr
            rest <- parseUntilEOL
            return (expr : rest)

parseFunction :: Parser Function
parseFunction = do
    pos <- currentPos
    consume TokFunc
    name <- expectIdent
    sig <- parseTypeSig
    consumeEOL
    consume TokIn
    consumeEOL
    body <- parseBlock
    return $ Function name sig body pos

parseTypeSig :: Parser TypeSig
parseTypeSig = do
    inputs <- parseTypes
    consume TokColon
    outputs <- parseTypes

    return $ TypeSig inputs outputs

parseTypes :: Parser [Type]
parseTypes = do
    tok <- peek
    case tokenType tok of
        TokIdent _ -> more
        TokStdop _ -> more
        _ -> return []
  where
    more = do
        t <- parseType
        case t of
            TStruct name -> parserError ("struct " ++ name ++ " must be passed by pointer")
            TAny -> parserError "function signatures cannot use 'any' (use ptr@any or a concrete type)"
            _ -> (t :) <$> parseTypes

parseType :: Parser Type
parseType = do
    tok <- nextToken
    case tokenType tok of
        TokStdop s -> checkedType (tokenPos tok) s
        TokIdent s -> checkedType (tokenPos tok) s
        _ -> parserErrorAt (tokenPos tok) "expected type"

checkedType :: Position -> String -> Parser Type
checkedType pos word = do
    names <- Parser $ \s -> Right (psNames s, s)
    case parseTypeString (`Set.member` names) word of
        Just t -> return t
        Nothing -> parserErrorAt pos ("unknown type: " ++ word)

parseTypeString :: (String -> Bool) -> String -> Maybe Type
parseTypeString known word = case word of
    "int64"   -> Just TInt64
    "float64" -> Just TFloat64
    "char"    -> Just TChar
    "any"     -> Just TAny
    _ | Just inner <- stripPrefix "ptr@" word -> TPtr <$> parseTypeString known inner
      | known word -> Just (TStruct word)
      | otherwise -> Nothing

parseStruct :: Parser TopLevelItem
parseStruct = do
    consume TokStruct
    pos <- tokenPos <$> peek
    name <- expectIdent
    when (name == "any" || any (`elem` ".@") name) $
        parserErrorAt pos ("invalid struct name: " ++ name)
    skipEOLs
    consume TokIn
    fields <- parseFields Set.empty
    when (null fields) $ parserErrorAt pos "struct must have at least one field"
    return (ItemStruct name pos fields)
  where
    parseFields seen = do
        skipEOLs
        tok <- peek
        case tokenType tok of
            TokEnd -> advance >> return []
            _ -> do
                field <- expectIdent
                when (Set.member field seen) $
                    parserErrorAt (tokenPos tok) ("duplicate field: " ++ field)
                t <- parseType
                when (t == TAny) $ parserError "field type cannot be any (use ptr@any)"
                rest <- parseFields (Set.insert field seen)
                return ((field, t) : rest)

data Layout = Layout
    { layoutSize :: Integer
    , layoutAlignment :: Integer
    , layoutFields :: Map.Map String (Integer, Type)
    } deriving (Eq, Show)

type Layouts = Map.Map String Layout

sizeofType :: Type -> Maybe Int
sizeofType t = case t of
    TInt64   -> Just 8
    TFloat64 -> Just 8
    TPtr _   -> Just 8
    TChar    -> Just 1
    TAny     -> Just 1
    TStruct _ -> Nothing

-- Only inline fields impose an ordering on layout computation.
buildLayouts :: [(String, Position, [(String, Type)])] -> Parser Layouts
buildLayouts defs = do
    _ <- foldM unique Set.empty defs
    foldM build Map.empty (stronglyConnComp nodes)
  where
    unique seen (name, pos, _)
        | Set.member name seen = parserErrorAt pos ("duplicate struct: " ++ name)
        | otherwise = return (Set.insert name seen)
    nodes = [(def, name, [dep | (_, TStruct dep) <- fields])
            | def@(name, _, fields) <- defs]
    build _ (CyclicSCC cycleDefs) =
        let (name, pos, _) = head cycleDefs
        in parserErrorAt pos ("recursive by-value struct: " ++ name)
    build layouts (AcyclicSCC (name, pos, fields)) = do
        let Layout end alignment offsets = foldl' (place layouts) (Layout 0 1 Map.empty) fields
            size = align end alignment
        when (size > toInteger (maxBound :: Int) - 7) $
            parserErrorAt pos ("struct too large: " ++ name)
        return (Map.insert name (Layout size alignment offsets) layouts)

    place layouts (Layout end alignment offsets) (field, t) =
        let (size, a) = case sizeofType t of
                Just n -> (toInteger n, toInteger n)
                Nothing -> let nested = layouts Map.! showType t
                           in (layoutSize nested, layoutAlignment nested)
            offset = align end a
        in Layout (offset + size) (max alignment a) (Map.insert field (offset, t) offsets)
    align n a = n + (-n) `mod` a

structSize :: Layouts -> String -> Integer
structSize layouts name = layoutSize (layouts Map.! name)

-- Struct storage is byte-addressed
storageType :: Type -> Type
storageType (TStruct _) = TChar
storageType (TPtr t) = TPtr (storageType t)
storageType t = t

resolveSize :: Layouts -> Expr -> Expr
resolveSize layouts (EStdop word pos)
    | Just name <- stripPrefix "sizeof@" word = EIntLit (structSize layouts name) pos
resolveSize _ expr = expr

fieldAccess :: Layouts -> String -> Position -> Maybe (Either String (Type, Type, [Expr]))
fieldAccess layouts word pos = do
    let (name, suffix) = break (== '.') word
    '.':field <- Just suffix
    layout <- Map.lookup name layouts
    return $ case Map.lookup field (layoutFields layout) of
        Nothing -> Left ("unknown field: " ++ word)
        Just (offset, t) -> Right (TPtr (TStruct name), TPtr t,
            [EStdop "ptr@char" pos, EIntLit offset pos, EStdop "+" pos, EStdop ("ptr@" ++ showType (storageType t)) pos])

parseBlock :: Parser Block
parseBlock = do
    pos <- currentPos
    stmts <- parseStatements
    consume TokEnd
    return $ Block stmts pos

parseStatements :: Parser [Statement]
parseStatements = do
    skipEOLs
    tok <- peek
    case tokenType tok of
        TokEnd  -> return []
        TokElif -> return []
        TokElse -> return []
        _ -> do
            stmt <- parseStatement
            rest <- parseStatements
            return (stmt : rest)

parseStatement :: Parser Statement
parseStatement = do
    tok <- peek
    case tokenType tok of
        TokLet     -> parseLetStatement
        TokVar     -> parseVarStatement
        TokDeclare -> parseDeclareStatement
        TokReturn  -> parseReturnStatement
        TokIf      -> parseIfStatement
        TokWhile   -> parseWhileStatement
        _          -> do
            expr <- parseExpr
            consumeEOL
            return $ SExpr expr

parseReturnStatement :: Parser Statement
parseReturnStatement = do
    pos <- tokenPos <$> peek
    consume TokReturn
    consumeEOL
    return (SReturn pos)

parseIfStatement :: Parser Statement
parseIfStatement = do
    stmt <- parseIfBranch TokIf
    consume TokEnd
    consumeEOL
    return stmt

parseIfBranch :: TokenType -> Parser Statement
parseIfBranch keyword = do
    pos <- tokenPos <$> peek
    consume keyword
    condition <- parseUntilThen
    consume TokThen
    consumeEOL
    thenStmts <- parseStatements
    skipEOLs
    tok <- peek
    elseStmts <- case tokenType tok of
        TokElif -> (:[]) <$> parseIfBranch TokElif
        TokElse -> do
            advance
            consumeEOL
            parseStatements
        _ -> return []

    let thenBlock = Block thenStmts pos
    let elseBlock = if null elseStmts then Nothing else Just (Block elseStmts pos)

    return $ SIf thenBlock elseBlock condition pos
  where
    parseUntilThen = do
        tok <- peek
        case tokenType tok of
            TokThen -> return []
            _       -> do
                expr <- parseExpr
                rest <- parseUntilThen
                return (expr : rest)

parseWhileStatement :: Parser Statement
parseWhileStatement = do
    pos <- tokenPos <$> peek
    consume TokWhile
    condition <- parseUntilDo
    consume TokDo
    consumeEOL
    body <- parseBlock
    return $ SWhile body condition pos
  where
    parseUntilDo = do
        tok <- peek
        case tokenType tok of
            TokDo -> return []
            _     -> do
                expr <- parseExpr
                rest <- parseUntilDo
                return (expr : rest)

parseLetStatement :: Parser Statement
parseLetStatement = do
    pos <- tokenPos <$> peek
    consume TokLet
    vars <- parseVarList
    consumeEOL
    return $ SLet vars pos
  where
    parseVarList = do
        tok <- peek
        case tokenType tok of
            TokIdent name -> do
                advance
                rest <- parseVarList
                return (name : rest)
            _ -> return []

parseVarStatement :: Parser Statement
parseVarStatement = do
    pos <- tokenPos <$> peek
    consume TokVar
    name <- expectIdent
    varType <- parseType
    consumeEOL
    return (SVar name varType pos)

parseDeclareStatement :: Parser Statement
parseDeclareStatement = do
    pos <- tokenPos <$> peek
    consume TokDeclare
    name <- expectIdent
    elemType <- parseType
    countExpr <- parseUntilEOL
    consumeEOL
    return (SDeclare name elemType countExpr pos)

parseExpr :: Parser Expr
parseExpr = do
    tok <- nextToken
    case tokenType tok of
        TokIntLit n    -> return $ EIntLit n (tokenPos tok)
        TokFloatLit f  -> return $ EFloatLit f (tokenPos tok)
        TokStringLit s -> return $ EStringLit s (tokenPos tok)
        TokCharLit c   -> return $ ECharLit c (tokenPos tok)
        TokStdop op
            | Just name <- stripPrefix "sizeof@" op -> do
                names <- Parser $ \s -> Right (psNames s, s)
                when (Set.notMember name names) $
                    parserErrorAt (tokenPos tok) ("unknown struct: " ++ name)
                return $ EStdop op (tokenPos tok)
            | Just _ <- stripPrefix "ptr@" op -> do
                _ <- checkedType (tokenPos tok) op
                return $ EStdop op (tokenPos tok)
            | otherwise -> return $ EStdop op (tokenPos tok)
        TokIdent name  -> return $ EIdent name (tokenPos tok)
        _ -> parserErrorAt (tokenPos tok) $
            "unexpected token in expression: " ++ show (tokenType tok)

skipEOLs :: Parser ()
skipEOLs = do
    tok <- peek
    case tokenType tok of
        TokEOL -> advance >> skipEOLs
        _ -> return ()

consumeEOL :: Parser ()
consumeEOL = do
    tok <- peek
    case tokenType tok of
        TokEOL -> advance
        TokEOF -> return ()
        _      -> return ()

peek :: Parser Token
peek = Parser $ \s -> case psTokens s of
    [] -> Left "unexpected end of input"
    (t:_) -> Right (t, s)

nextToken :: Parser Token
nextToken = Parser $ \s -> case psTokens s of
    [] -> Left "unexpected end of input"
    (t:ts) -> Right (t, s { psTokens = ts, psPos = tokenPos t })

advance :: Parser ()
advance = nextToken >> return ()

consume :: TokenType -> Parser ()
consume expected = do
    tok <- nextToken
    when (tokenType tok /= expected) $
        parserErrorAt (tokenPos tok) $
            "expected " ++ show expected ++ " but got " ++ show (tokenType tok)

expectIdent :: Parser String
expectIdent = do
    tok <- nextToken
    case tokenType tok of
        TokIdent name -> return name
        _ -> parserErrorAt (tokenPos tok) "expected identifier"

eof :: Parser ()
eof = do
    tok <- peek
    case tokenType tok of
        TokEOF -> return ()
        _ -> parserErrorAt (tokenPos tok) "expected end of file"

currentPos :: Parser Position
currentPos = Parser $ \s -> Right (psPos s, s)

parserError :: String -> Parser a
parserError msg = do
    pos <- currentPos
    parserErrorAt pos msg

parserErrorAt :: Position -> String -> Parser a
parserErrorAt pos msg = Parser $ \_ -> Left $ show pos ++ ": error: " ++ msg

showProgram :: Program -> String
showProgram prog = unlines $
    map showFunction (progFuncs prog) ++
    ["<main code>"]

showFunction :: Function -> String
showFunction (Function name (TypeSig ins outs) _body _pos) =
    "func " ++ name ++ " " ++
    unwords (map showType ins) ++ " : " ++
    unwords (map showType outs) ++ " in ... end"

showType :: Type -> String
showType TInt64    = "int64"
showType TFloat64  = "float64"
showType TChar     = "char"
showType (TPtr t)  = "ptr@" ++ showType t
showType TAny      = "any"
showType (TStruct name) = name
