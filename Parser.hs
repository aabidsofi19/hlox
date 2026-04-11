module Parser where

import qualified ChunkBuilder as CB
import qualified Chunks as C
import qualified Data.Map as Map
import qualified Lexer
import qualified Value as V

data TokenPos = Nud | Led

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
tokenToOpCode Nud tokenType = case tokenType of
  Lexer.Minus -> [C.OpNegate]
  Lexer.Bang -> [C.OpNot]

-------------------------------------------------
-- Token semantic functions (emit bytecode)

type RunToken =
  Lexer.Token ->
  Lexer.Tokens ->
  CB.ChunkBuilder ->
  (CB.ChunkBuilder, Lexer.Tokens)

binaryOperator :: TokenPos -> RunToken
binaryOperator tokenPos token@(Lexer.Token {Lexer.tokenType, Lexer.line}) tokens cb =
  let (operandCb, rTokens) =
        parseExpr tokens (snd $ bindingPower tokenPos tokenType) cb
      cb' = writeOps (tokenToOpCode tokenPos tokenType) operandCb
   in (cb', rTokens)
  where
    writeOps :: [C.OpCode] -> CB.ChunkBuilder -> CB.ChunkBuilder
    writeOps [] cb = cb
    writeOps (op : ops) cb =
      let cb' = CB.writeOpCode op line cb
       in writeOps ops cb'

-------------------------------------------------
-- Helpers

dispatch :: String -> Map.Map Lexer.TokenType RunToken -> RunToken
dispatch errMsg table token@(Lexer.Token {Lexer.tokenType}) tokens cb =
  case Map.lookup tokenType table of
    Just f -> f token tokens cb
    Nothing -> error $ errMsg ++ show tokenType ++ ">"

consume :: Lexer.TokenType -> String -> Lexer.Tokens -> Lexer.Tokens
consume tokenType err tokens = case tokens of
  (token : rest) | Lexer.tokenType token == tokenType -> rest
  _ -> error err

-------------------------------------------------
-- NUD handlers

grouping :: RunToken
grouping _ tokens cb =
  let (cb', tokens') = parseExpr tokens 0 cb
      tokens'' = consume Lexer.RightParen "Expect ')' after grouping." tokens'
   in (cb', tokens'')

stringLiteral :: RunToken
stringLiteral token@(Lexer.Token {Lexer.lexeme, Lexer.tokenType = Lexer.StringLiteral, Lexer.line}) tokens cb =
  let value = V.StringV lexeme
   in (CB.writeConstant value line cb, tokens)

numberLiteral :: RunToken
numberLiteral token@(Lexer.Token {Lexer.lexeme, Lexer.tokenType = Lexer.NumberLiteral, Lexer.line}) tokens cb =
  let value = V.DoubleV (read lexeme :: Double)
   in (CB.writeConstant value line cb, tokens)

constant :: V.Value -> RunToken
constant value token@(Lexer.Token {Lexer.line}) tokens cb = (CB.writeConstant value line cb, tokens)

-------------------------------------------------
-- LED handlers

factorial :: RunToken
factorial token tokens cb =
  let cb' = CB.writeOpCode C.OpFactorial (Lexer.line token) cb
   in (cb', tokens)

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
runTokenNud = dispatch "TokenType < not supported at beginning of expression: " nudMap

runTokenLed :: RunToken
runTokenLed = dispatch "TokenType < not supported after expression: " ledMap

hasLed :: Lexer.TokenType -> Bool
hasLed = (`Map.member` ledMap)

-------------------------------------------------
-- Parse entry

parse :: Lexer.Tokens -> C.Chunk
parse tokens =
  CB.buildChunk $
    CB.writeOpCode C.OpReturn 0 $
      fst (parseExpr tokens 0 CB.initBuilder)

-------------------------------------------------
-- Pratt parser loop

parseExpr :: Lexer.Tokens -> Int -> CB.ChunkBuilder -> (CB.ChunkBuilder, Lexer.Tokens)
parseExpr [] _ cb = (cb, [])
parseExpr (current : tokens) minBp cb =
  let (cb', tokens') = runTokenNud current tokens cb
   in loop tokens' cb'
  where
    loop [] cb = (cb, [])
    loop tokens@(op : tokens') cb
      | not (hasLed t) = (cb, tokens)
      | fst (bindingPower Led t) < minBp = (cb, tokens)
      | otherwise =
          let (cb', nextTokens) = runTokenLed op tokens' cb
           in loop nextTokens cb'
      where
        t = Lexer.tokenType op
