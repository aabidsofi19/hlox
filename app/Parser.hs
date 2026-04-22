module Parser where

import qualified ChunkBuilder as CB
import Chunks (OpCode (OpPrint))
import qualified Chunks as C
import Control.Monad (unless, when)
import Control.Monad.State
import Data.ByteString (cons)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import Lexer (Token)
import qualified Lexer
import Object (Heap, ObjRef, StringRef, newStringObj)
import StorableHelper (parseDouble)
import qualified Value as V

data TokenPos = Nud | Led

type SyntaxError = String

type SyntaxErrors = [SyntaxError]

type ParseResult = (CB.ChunkBuilder, Lexer.Tokens, SyntaxErrors)

data ParserState_ = ParserState
  { tokens :: Lexer.Tokens,
    previous :: Maybe Lexer.Token,
    heap :: Heap,
    chunkBuilder :: CB.ChunkBuilder,
    errors :: SyntaxErrors,
    panicMode :: Bool -- if we run into an error during parsing , panicMode  is set to true to prevent cascading errors
    -- till we can syncronise at the statement boundaries
  }

type Parser = StateT ParserState_ IO

-------------------------------------------------
-- Operator Binding Powers (Pratt)
precNone = (0, 0)

precOr = (10, 11)

precAnd = (20, 21)

precEquality = (30, 31)

precCompare = (40, 41)

precTerm = (50, 51)

precFactor = (60, 61)

precPrefix = (0, 70)

precPostfix = (80, 0)

data OperatorInfo = OperatorInfo
  { opCode :: [C.OpCode],
    run :: RunToken,
    bindingpower :: (Int, Int)
  }

operatorInfo :: TokenPos -> Lexer.TokenType -> OperatorInfo
operatorInfo Led tokenType = case tokenType of
  Lexer.Plus -> OperatorInfo {opCode = [C.OpAdd], run = runInfix, bindingpower = precTerm}
  Lexer.Minus -> OperatorInfo {opCode = [C.OpSubtract], run = runInfix, bindingpower = precTerm}
  Lexer.Asterisk -> OperatorInfo {opCode = [C.OpMultiply], run = runInfix, bindingpower = precFactor}
  Lexer.Slash -> OperatorInfo {opCode = [C.OpDivide], run = runInfix, bindingpower = precFactor}
  Lexer.Greater -> OperatorInfo {opCode = [C.OpGreater], run = runInfix, bindingpower = precCompare}
  Lexer.GreaterEqual -> OperatorInfo {opCode = [C.OpGreaterEqual], run = runInfix, bindingpower = precCompare}
  Lexer.Less -> OperatorInfo {opCode = [C.OpLess], run = runInfix, bindingpower = precCompare}
  Lexer.LessEqual -> OperatorInfo {opCode = [C.OpLessEqual], run = runInfix, bindingpower = precCompare}
  Lexer.DoubleEqual -> OperatorInfo {opCode = [C.OpEqual], run = runInfix, bindingpower = precEquality}
  Lexer.BangEqual -> OperatorInfo {opCode = [C.OpEqual, C.OpNot], run = runInfix, bindingpower = precEquality}
  Lexer.And -> OperatorInfo {opCode = [C.OpAnd], run = runInfix, bindingpower = precAnd}
  Lexer.Or -> OperatorInfo {opCode = [C.OpOr], run = runInfix, bindingpower = precOr}
  Lexer.Bang -> OperatorInfo {opCode = [C.OpFactorial], run = factorial, bindingpower = precPostfix}
  _ -> OperatorInfo {opCode = [], bindingpower = precNone, run = runUnknown}
  where
    runInfix = binaryOperator Led
    runUnknown Lexer.Token {Lexer.line} = pushError (syntaxError line $ "token " ++ show tokenType ++ " cant be used as an infix operator")
operatorInfo Nud tokenType = case tokenType of
  Lexer.Minus -> OperatorInfo {opCode = [C.OpNegate], run = runPrefix, bindingpower = precPrefix}
  Lexer.Bang -> OperatorInfo {opCode = [C.OpNot], run = runPrefix, bindingpower = precPrefix}
  Lexer.LeftParen -> OperatorInfo {opCode = [], run = grouping, bindingpower = precNone}
  Lexer.StringLiteral -> OperatorInfo {opCode = [], run = stringLiteral, bindingpower = precNone}
  Lexer.NumberLiteral -> OperatorInfo {opCode = [], run = numberLiteral, bindingpower = precNone}
  Lexer.TRUE -> OperatorInfo {opCode = [], run = constant (V.BoolV True), bindingpower = precNone}
  Lexer.FALSE -> OperatorInfo {opCode = [], run = constant (V.BoolV False), bindingpower = precNone}
  Lexer.Nil -> OperatorInfo {opCode = [], run = constant V.NilV, bindingpower = precNone}
  Lexer.Identifier -> OperatorInfo {opCode = [], run = variable, bindingpower = precNone}
  _ -> OperatorInfo {opCode = [], bindingpower = precNone, run = runUnknown}
  where
    runPrefix = binaryOperator Nud
    runUnknown Lexer.Token {Lexer.line} = pushError (syntaxError line $ "token " ++ show tokenType ++ " cant be used as a prefix operator")

-------------------------------------------------

-------------------------------------------------
-- Token semantic functions (emit bytecode)

type RunToken = Lexer.Token -> Parser ()

writeOps :: [C.OpCode] -> Int -> Parser ()
writeOps [] _ = pure ()
writeOps (op : ops) line = do
  cb <- getCB
  putCB $ CB.writeOpCode op line cb
  writeOps ops line

binaryOperator :: TokenPos -> RunToken
binaryOperator tokenPos token@(Lexer.Token {tokenType, Lexer.line}) = do
  let OperatorInfo {bindingpower = (_, rightBp), opCode} = operatorInfo tokenPos tokenType
  parseExpr rightBp
  writeOps opCode line

-- -- Helpers

syntaxError :: Int -> String -> String
syntaxError line msg =
  "SyntaxError:  " ++ lineMsg ++ msg
  where
    lineMsg = if line == 0 then "at the end " else "at line [" ++ show line ++ "] "

consume :: Lexer.TokenType -> String -> Parser (Lexer.Token)
consume tokenType msg = do
  next@(Lexer.Token {Lexer.tokenType = nextTokenType, Lexer.line}) <- peek
  if nextTokenType == tokenType
    then do
      advance
      pure ()
    else do
      pushError $ syntaxError line msg

  pure next

-- -- NUD handlers
grouping :: RunToken
grouping _ = do
  parseExpr 0 -- again start we 0 as min bp
  consume Lexer.RightParen "Expect ')' after grouping."
  pure ()

stringLiteral :: RunToken
stringLiteral (Lexer.Token {Lexer.lexeme, Lexer.tokenType = Lexer.StringLiteral, Lexer.line}) = do
  heap <- getHeap
  stringObj <- liftIO $ newStringObj heap lexeme
  let value = V.toValue stringObj
  emitConstant (V.toValue stringObj) line

numberLiteral :: RunToken
numberLiteral token@(Lexer.Token {tokenType, Lexer.line, Lexer.lexeme}) = do
  case parseDouble lexeme of
    Just v -> emitConstant (V.DoubleV v) line
    Nothing -> pushError "Failed to parse number literal"

constant :: V.Value -> RunToken
constant value Lexer.Token {Lexer.line} = emitConstant value line

variable :: RunToken
variable token = namedVariable token

namedVariable :: RunToken
namedVariable token@Lexer.Token {Lexer.line} = do
  cIndx <- emitIdentifierConstant token
  writeOps [C.OpGetGlobal] line
  emitByte $ fromIntegral cIndx

-- -- LED handlers
factorial :: RunToken
factorial token =
  writeOps [C.OpFactorial] (Lexer.line token)

runToken :: TokenPos -> RunToken
runToken tokenPos token@(Lexer.Token {Lexer.tokenType}) = do
  let OperatorInfo {run} = operatorInfo tokenPos tokenType
  run token

getCurrentLine :: Parser Int
getCurrentLine = do
  Lexer.Token {Lexer.line} <- peek
  pure line

getCB :: Parser CB.ChunkBuilder
getCB = gets chunkBuilder

getHeap :: Parser Object.Heap
getHeap = gets heap

putCB :: CB.ChunkBuilder -> Parser ()
putCB cb = do
  st <- get
  put st {chunkBuilder = cb}

emitConstant :: V.Value -> Int -> Parser ()
emitConstant value line = do
  cb <- getCB
  putCB $ CB.writeConstant value line cb

modifyCB :: (CB.ChunkBuilder -> CB.ChunkBuilder) -> Parser ()
modifyCB f = do
  cb <- getCB
  let newCb = f cb
  putCB newCb
  pure ()

modifyCB' :: (CB.ChunkBuilder -> (CB.ChunkBuilder, a)) -> Parser a
modifyCB' f = do
  cb <- getCB
  let (newCb, r) = f cb
  putCB newCb
  pure r

emitByte :: C.Byte -> Parser ()
emitByte byte = do
  linno <- getCurrentLine
  modifyCB $ CB.writeByte byte linno

-- returns the next token in stream to be processed
peek :: Parser Lexer.Token
peek = do
  tkns <- gets tokens
  case tkns of
    x : _ -> pure x
    [] -> error "peek: no tokens (lexer must append EOF)" -- ok invariant

-- returns the current token to process and advances the cursor to next
advance :: Parser Lexer.Token
advance = do
  state <- get
  case tokens state of
    current : remaining -> do
      put state {tokens = remaining, previous = Just current}
      pure current
    [] -> error "advance: no tokens (lexer must append EOF)" -- ok invariant

-- Checks if the next token in parser matches the tokenType and then advances and returns true else returns false
match :: Lexer.TokenType -> Parser Bool
match matchTokenType = do
  Lexer.Token {Lexer.tokenType} <- peek
  if tokenType == matchTokenType
    then do
      advance
      pure True
    else
      pure False

pushError :: SyntaxError -> Parser ()
pushError err = do
  st <- get
  unless (panicMode st) $ do
    -- only push new error if we are not already in panic mode
    put st {errors = err : errors st, panicMode = True}

syncTokens =
  [ Lexer.Class,
    Lexer.Fun,
    Lexer.Var,
    Lexer.For,
    Lexer.If,
    Lexer.While,
    Lexer.Print,
    Lexer.Return
  ]

recoverFromPanic :: Parser () -- at the statement boundaries we try to recover from panicMode  as continue parsing
recoverFromPanic = do
  st@(ParserState {panicMode}) <- get
  when panicMode $ do
    put st {panicMode = False}
    recover
  where
    recover = do
      next <- peek
      prev <- gets (fmap Lexer.tokenType . previous)
      unless (prev == Just Lexer.Semicolon) $ case Lexer.tokenType next of
        Lexer.Eof -> pure ()
        t | t `elem` syncTokens -> pure ()
        _ -> do
          advance
          recover

parse :: Lexer.Tokens -> Heap -> IO (SyntaxErrors, C.Chunk)
parse tokens heap = do
  let parserState =
        ParserState
          { tokens = tokens,
            heap = heap,
            errors = [],
            panicMode = False,
            previous = Nothing,
            chunkBuilder = CB.initBuilder
          }

  (_, finalState) <- runStateT parseProgram parserState
  let cb = chunkBuilder finalState
  let errs = errors finalState
  let chunk = CB.buildChunk $ CB.writeOpCode C.OpReturn 0 cb
  pure (errs, chunk)

-- a program / script is a list of declarations
parseProgram :: Parser ()
parseProgram = do
  next <- peek
  unless (Lexer.tokenType next == Lexer.Eof) $ do
    parseDeclaration
    parseProgram

parseDeclaration :: Parser ()
parseDeclaration = do
  matchesVarDecl <- match Lexer.Var
  if matchesVarDecl
    then parseVariableDeclaration
    else parseStatement

  recoverFromPanic

emitIdentifierConstant :: Lexer.Token -> Parser C.ConstantIndex
emitIdentifierConstant (Lexer.Token {Lexer.lexeme}) = do
  ParserState {heap, chunkBuilder} <- get
  stringRef <- liftIO $ Object.newStringObj heap lexeme
  let identifierValue = V.toValue stringRef
  modifyCB' $ CB.addConstant identifierValue

defineVariable :: C.ConstantIndex -> Parser ()
defineVariable cIndx = do
  line <- getCurrentLine
  modifyCB $ CB.writeDefineGlobalIdentifier cIndx line

parseVariableDeclaration :: Parser ()
parseVariableDeclaration = do
  heap <- getHeap
  line <- getCurrentLine
  identifier <- consume Lexer.Identifier "Expect variable name."
  matchedAssignment <- match Lexer.Equal
  if matchedAssignment
    then parseExpr 0
    else writeOps [C.OpNil] line

  consume Lexer.Semicolon "Expect ; after variable declaration"
  identifierCIndx <- emitIdentifierConstant identifier
  defineVariable identifierCIndx

  pure ()

-- add identifier to constants

parseStatement :: Parser ()
parseStatement = do
  matchesPrint <- match Lexer.Print
  if matchesPrint
    then parsePrint
    else parseExpressionStatement

-- print is already consumed by match
parsePrint :: Parser ()
parsePrint = do
  line <- getCurrentLine
  parseExpr 0
  consume Lexer.Semicolon "Expect ; after a print statement."
  writeOps [C.OpPrint] line
  pure ()

-- used when writing an expression in context where a statement is neeeded
-- eg to a call a function or evaluate and assignment for its sideeffects
parseExpressionStatement :: Parser ()
parseExpressionStatement = do
  line <- getCurrentLine
  parseExpr 0
  consume Lexer.Semicolon "Expect ; after an expression statement."
  writeOps [C.OpPop] line
  pure ()

-- -- Pratt parser loop
parseExpr :: Int -> Parser ()
parseExpr minBp = do
  lhs <- advance
  runToken Nud lhs
  loopRhs
  where
    loopRhs :: Parser ()
    loopRhs = do
      op@(Lexer.Token {Lexer.tokenType}) <- peek
      let OperatorInfo {bindingpower = (leftBp, rightBp), run} = operatorInfo Led tokenType
      case tokenType of
        Lexer.Eof -> pure () -- break at end
        tokenType | leftBp < minBp || leftBp == 0 -> pure ()
        tokenType -> do
          advance -- we only peeked before
          run op
          loopRhs
