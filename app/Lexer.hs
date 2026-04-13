module Lexer where

import Data.Char
import qualified Data.Map as Map
import qualified Value

data TokenType
  = Whitespace
  | Plus
  | Minus
  | Asterisk
  | Slash
  | Comma
  | Semicolon
  | Bang
  | Equal
  | LeftBrace
  | RightBrace
  | LeftParen
  | RightParen
  | Identifier
  | StringLiteral
  | NumberLiteral
  | If
  | Else
  | Var
  | Fun
  | Class
  | While
  | For
  | Or
  | And
  | TRUE
  | FALSE
  | Return
  | DoubleEqual
  | BangEqual
  | LessEqual
  | GreaterEqual
  | Less
  | Greater
  | Nil
  | Super
  | This
  | Print
  | Eof
  deriving (Show, Eq, Ord)

data Token = Token
  { tokenType :: TokenType,
    line :: Int,
    lexeme :: String
  }
  deriving (Show, Eq)

type Tokens = [Token]

type Code = [Char]

type ScanResult = Either (String, Code) (Maybe Token, Int, Code)

-- Scanner for a single token, takes code, current line and returns ScanResult
type Scanner = Code -> Int -> ScanResult

emitToken :: TokenType -> String -> Int -> Code -> ScanResult
emitToken tokenType lexeme line code =
  Right (Just Token {tokenType = tokenType, line = line, lexeme = lexeme}, line, code)

skipToken :: Int -> Code -> ScanResult
skipToken line code =
  Right (Nothing, line, code)

emitError :: String -> Int -> Code -> ScanResult
emitError msg line code = Left (("SyntaxError [Line:" ++ (show line) ++ "] " ++ msg), code)

lexemeToKeywordMap :: Map.Map String TokenType
lexemeToKeywordMap =
  Map.fromList
    [ ("for", For),
      ("while", While),
      ("fun", Fun),
      ("class", Class),
      ("if", If),
      ("else", Else),
      ("return", Return),
      ("print", Print),
      ("or", Or),
      ("and", And),
      ("var", Var),
      ("true", TRUE),
      ("false", FALSE),
      ("nil", Nil),
      ("super", Super),
      ("this", This)
    ]

scanTokens :: Code -> Either [String] Tokens
scanTokens code = case scanTokens' code [] 1 [] of
  (tokens, []) -> Right (reverse tokens)
  (_, errors) -> Left errors

scanTokens' :: Code -> Tokens -> Int -> [String] -> (Tokens, [String])
scanTokens' [] tokens line errors =
  ((Token {tokenType = Eof, line = line, lexeme = ""} : tokens), errors)
scanTokens' code tokens line errors =
  case (scanToken code line) of
    -- put an EOF at end and terminate
    (Right (Just token, line, [])) ->
      ((Token {tokenType = Eof, line = line, lexeme = ""} : token : tokens), errors)
    -- skip whitespaces, comments, etc
    (Right (Nothing, line, remainingCode)) ->
      scanTokens' remainingCode tokens line errors
    -- produce a new token
    (Right (Just token, line, remainingCode)) ->
      scanTokens' remainingCode (token : tokens) line errors
    (Left (errMsg, remainingCode)) -> scanTokens' remainingCode tokens line (errMsg : errors)

scanComment :: Scanner
scanComment code line =
  skipToken line remainingCode
  where
    remainingCode = dropWhile (\x -> x /= '\n') code

scanIdentifierOrKeyword :: Scanner
scanIdentifierOrKeyword code line =
  case Map.lookup lexeme lexemeToKeywordMap of
    -- if not an keyword then we consider it an identifier
    Nothing -> emitToken Identifier lexeme line remainingCode
    Just tokenType -> emitToken tokenType lexeme line remainingCode
  where
    (lexeme, remainingCode) = span isAlphaNum code

scanNumber :: Scanner
scanNumber code line =
  emitToken NumberLiteral lexeme line remainingCode
  where
    (intPart, afterInt) = span isDigit code

    (lexeme, remainingCode) = case afterInt of
      '.' : c : xs
        | isDigit c ->
            let (fracPart, remainingCode) = span isDigit xs
             in (intPart ++ ['.', c] ++ fracPart, remainingCode)
      _ -> (intPart, afterInt)

scanString :: Scanner
scanString ('"' : code) line = case afterTerm of
  '"' : remainingCode -> emitToken StringLiteral str lines remainingCode
  remainingCode -> emitError "Unterminated string" lines remainingCode
  where
    (str, afterTerm) = span (/= '"') code
    lines = line + (count '\n' str)
scanString _ _ = error "scanString called incorrectly"

scanToken :: Scanner
scanToken code line =
  case code of
    '+' : xs -> emit Plus "+" line xs
    '-' : xs -> emit Minus "-" line xs
    '*' : xs -> emit Asterisk "*" line xs
    '(' : xs -> emit LeftParen "(" line xs
    ')' : xs -> emit RightParen ")" line xs
    '{' : xs -> emit LeftBrace "{" line xs
    '}' : xs -> emit RightBrace "}" line xs
    ';' : xs -> emit Semicolon ";" line xs
    ',' : xs -> emit Comma "," line xs
    '=' : '=' : xs -> emit DoubleEqual "==" line xs
    '!' : '=' : xs -> emit BangEqual "!=" line xs
    '>' : '=' : xs -> emit GreaterEqual ">=" line xs
    '<' : '=' : xs -> emit LessEqual "<=" line xs
    '/' : '/' : xs -> scanComment xs line
    '=' : xs -> emit Equal "=" line xs
    '!' : xs -> emit Bang "!" line xs
    '>' : xs -> emit Greater ">" line xs
    '<' : xs -> emit Less "<" line xs
    '/' : xs -> emit Slash "/" line xs
    code@(c : _) | isAlpha c -> scanIdentifierOrKeyword code line
    code@(c : _) | isNumber c -> scanNumber code line
    code@('"' : _) -> scanString code line
    '\n' : xs -> skip (line + 1) xs
    c : xs
      | c == ' ' || c == '\r' || c == '\t' ->
          skip line xs
    c : xs ->
      emitError ("Unexpected Character " ++ [c]) line xs
  where
    emit = emitToken
    skip = skipToken

-- utils

count :: (Eq a) => a -> [a] -> Int
count x = length . filter (== x)
