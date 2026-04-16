module Parser where

import qualified ChunkBuilder as CB
import qualified Chunks as C
import qualified Data.Map as Map
import qualified Lexer
import Object (newStringObj)
import qualified Value as V

data TokenPos = Nud | Led

type SyntaxError = String

type SyntaxErrors = [SyntaxError]

type ParseResult = (CB.ChunkBuilder, Lexer.Tokens, SyntaxErrors)

-------------------------------------------------
-- Operator Binding Powers (Pratt)

bindingPower :: TokenPos -> Lexer.TokenType -> (Int, Int)
-- PREFIX
bindingPower Nud Lexer.Minus = (0, 60)
-- INFIX
bindingPower Led Lexer.Plus = (40, 41)
bindingPower Led Lexer.Minus = (40, 41)
bindingPower Led Lexer.Asterisk = (50, 51)
bindingPower Led Lexer.Slash = (50, 51)
-- POSTFIX
bindingPower Led Lexer.Bang = (70, 70)
bindingPower _ _ = (0, 0)

-------------------------------------------------
-- Token → Opcode

tokenToOpCode :: TokenPos -> Lexer.TokenType -> [C.OpCode]
tokenToOpCode Led tokenType = case tokenType of
  Lexer.Plus -> [C.OpAdd]
  Lexer.Minus -> [C.OpSubtract]
  Lexer.Asterisk -> [C.OpMultiply]
  Lexer.Slash -> [C.OpDivide]
  Lexer.Greater -> [C.OpGreater]
  Lexer.GreaterEqual -> [C.OpGreaterEqual]
  Lexer.Less -> [C.OpLess]
  Lexer.LessEqual -> [C.OpLessEqual]
  Lexer.DoubleEqual -> [C.OpEqual]
  Lexer.BangEqual -> [C.OpEqual, C.OpNot]
  Lexer.And -> [C.OpAnd]
  Lexer.Or -> [C.OpOr]
  _ -> error $ "token " ++ show tokenType ++ "cant be used as an operator"
tokenToOpCode Nud tokenType = case tokenType of
  Lexer.Minus -> [C.OpNegate]
  Lexer.Bang -> [C.OpNot]
  _ -> error $ "token " ++ show tokenType ++ "cant be used as a prefix operator"

-------------------------------------------------
-- Token semantic functions (emit bytecode)

type RunToken =
  Lexer.Token ->
  Lexer.Tokens ->
  CB.ChunkBuilder ->
  ParseResult

binaryOperator :: TokenPos -> RunToken
binaryOperator tokenPos (Lexer.Token {Lexer.tokenType, Lexer.line}) tokens cb =
  let (operandCb, rTokens, errs) =
        parseExpr tokens (snd $ bindingPower tokenPos tokenType) [] cb
      cb' = writeOps (tokenToOpCode tokenPos tokenType) operandCb
   in (cb', rTokens, errs)
  where
    writeOps :: [C.OpCode] -> CB.ChunkBuilder -> CB.ChunkBuilder
    writeOps [] cb' = cb'
    writeOps (op : ops) cb' =
      let cb'' = CB.writeOpCode op line cb'
       in writeOps ops cb''

-------------------------------------------------
-- Helpers

operatorPosSyntaxError :: TokenPos -> Lexer.Token -> String
operatorPosSyntaxError tokenPos (Lexer.Token {Lexer.tokenType, Lexer.line}) =
  "SyntaxError: at line [" ++ (show line) ++ "] Cant use " ++ (show tokenType) ++ posMsg
  where
    posMsg = case tokenPos of
      Nud -> " at the start of expression"
      Led -> " after an expression"

syntaxError :: Int -> String -> String
syntaxError line msg =
  "SyntaxError:  " ++ lineMsg ++ msg
  where
    lineMsg = if line == 0 then "at the end " else ("at line [" ++ (show line) ++ "] ")

dispatch :: (Lexer.Token -> String) -> Map.Map Lexer.TokenType RunToken -> RunToken
dispatch errMsg table token@(Lexer.Token {Lexer.tokenType}) tokens cb =
  case Map.lookup tokenType table of
    Just f -> f token tokens cb
    -- Nothing -> error $ errMsg ++ show tokenType ++ ">"
    Nothing -> (cb, tokens, [errMsg token])

consume :: Lexer.TokenType -> String -> Lexer.Tokens -> Either SyntaxError Lexer.Tokens
consume tokenType msg tokens = case tokens of
  (token : rest) | Lexer.tokenType token == tokenType -> Right rest
  [] -> Left (syntaxError 0 msg)
  (token : _) -> Left (syntaxError (Lexer.line token) msg)

-------------------------------------------------
-- NUD handlers

grouping :: RunToken
grouping _ tokens cb =
  let (cb', tokens', errs') = parseExpr tokens 0 [] cb
      tokensRes = consume Lexer.RightParen "Expect ')' after grouping." tokens'
   in case tokensRes of
        Right tokens'' -> (cb', tokens'', errs')
        Left msg -> (cb', tokens', msg : errs')

stringLiteral :: RunToken
stringLiteral (Lexer.Token {Lexer.lexeme, Lexer.tokenType = Lexer.StringLiteral, Lexer.line}) tokens cb =
  let stringObj = newStringObj lexeme
      value = V.toValue stringObj
   in (CB.writeConstant value line cb, tokens, [])
stringLiteral token tokens cb = (cb, tokens, ["Cant convert token " ++ show token ++ " to string"])

numberLiteral :: RunToken
numberLiteral (Lexer.Token {Lexer.lexeme, Lexer.tokenType = Lexer.NumberLiteral, Lexer.line}) tokens cb =
  let value = V.DoubleV (read lexeme :: Double)
   in (CB.writeConstant value line cb, tokens, [])
numberLiteral token tokens cb = (cb, tokens, ["Cant convert token " ++ show token ++ " to number"])

constant :: V.Value -> RunToken
constant value (Lexer.Token {Lexer.line}) tokens cb = (CB.writeConstant value line cb, tokens, [])

-------------------------------------------------
-- LED handlers

factorial :: RunToken
factorial token tokens cb =
  let cb' = CB.writeOpCode C.OpFactorial (Lexer.line token) cb
   in (cb', tokens, [])

-------------------------------------------------
-- Pratt tables

ledMap :: Map.Map Lexer.TokenType RunToken
ledMap =
  Map.fromList
    [ (Lexer.Plus, binaryOperator Led),
      (Lexer.Minus, binaryOperator Led),
      (Lexer.Asterisk, binaryOperator Led),
      (Lexer.Slash, binaryOperator Led),
      (Lexer.Greater, binaryOperator Led),
      (Lexer.GreaterEqual, binaryOperator Led),
      (Lexer.Less, binaryOperator Led),
      (Lexer.LessEqual, binaryOperator Led),
      (Lexer.DoubleEqual, binaryOperator Led),
      (Lexer.BangEqual, binaryOperator Led),
      (Lexer.Bang, factorial)
    ]

nudMap :: Map.Map Lexer.TokenType RunToken
nudMap =
  Map.fromList
    [ (Lexer.Minus, binaryOperator Nud),
      (Lexer.Bang, binaryOperator Nud),
      (Lexer.LeftParen, grouping),
      (Lexer.StringLiteral, stringLiteral),
      (Lexer.NumberLiteral, numberLiteral),
      (Lexer.TRUE, constant (V.BoolV True)),
      (Lexer.FALSE, constant (V.BoolV False)),
      (Lexer.Nil, constant V.NilV)
    ]

runTokenNud :: RunToken
runTokenNud = dispatch (operatorPosSyntaxError Nud) nudMap

runTokenLed :: RunToken
runTokenLed = dispatch (operatorPosSyntaxError Led) ledMap

hasLed :: Lexer.TokenType -> Bool
hasLed = (`Map.member` ledMap)

-------------------------------------------------
-- Parse entry

parse :: Lexer.Tokens -> Either SyntaxErrors C.Chunk
parse tokens =
  let parseResult = parseExpr tokens 0 [] CB.initBuilder
   in case parseResult of
        (cb, _, []) -> Right (CB.buildChunk $ CB.writeOpCode C.OpReturn 0 cb)
        (_, _, errs) -> Left errs

-------------------------------------------------
-- Pratt parser loop

parseExpr :: Lexer.Tokens -> Int -> SyntaxErrors -> CB.ChunkBuilder -> ParseResult
parseExpr [] _ errs cb = (cb, [], errs)
parseExpr (current : tokens) minBp errs cb =
  let (cb', tokens', errs') = runTokenNud current tokens cb
   in loop tokens' (errs ++ errs') cb'
  where
    loop :: Lexer.Tokens -> SyntaxErrors -> CB.ChunkBuilder -> ParseResult
    loop tokens errs cb =
      case tokens of
        [] -> (cb, [], errs)
        (op : rest)
          | not (hasLed (Lexer.tokenType op)) ->
              (cb, tokens, errs)
          | fst (bindingPower Led (Lexer.tokenType op)) < minBp ->
              (cb, tokens, errs)
          | otherwise ->
              let (cb', tokens', errs') = runTokenLed op rest cb
               in loop tokens' (errs ++ errs') cb'
