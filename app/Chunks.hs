{-# LANGUAGE OverloadedRecordDot #-}

module Chunks where

import Data.Array as A
import Data.Array.Unboxed as UA
import Data.Word
import Value as Value

type LineNo = Int

type Byte = Word8

-- OPCODES
data OpCode
  = OpReturn
  | OpConstant
  | OpNegate
  | OpAdd
  | OpSubtract
  | OpMultiply
  | OpDivide
  | OpFactorial
  | OpEqual
  | OpGreater
  | OpLess
  | OpGreaterEqual
  | OpLessEqual
  | OpNot
  | OpOr
  | OpAnd
  deriving (Show, Eq, Enum)

isBinaryOp :: OpCode -> Bool
isBinaryOp op =
  op
    `elem` [ OpAdd,
             OpSubtract,
             OpMultiply,
             OpDivide,
             OpEqual,
             OpGreater,
             OpLess,
             OpGreaterEqual,
             OpLessEqual,
             OpOr,
             OpAnd
           ]

opcodeToByte :: OpCode -> Byte
opcodeToByte = fromIntegral . fromEnum

byteToOpcode :: Byte -> OpCode
byteToOpcode b = toEnum (fromIntegral b)

data Chunk = Chunk
  { code :: UA.Array Int Byte,
    lineNumbers :: UA.UArray Int LineNo,
    constants :: A.Array Int Value.Value
  }
  deriving (Show)

initChunk :: Chunk
initChunk = Chunk {code = UA.listArray (0, 0) [], lineNumbers = UA.listArray (0, 0) [], constants = A.listArray (0, 0) []}

getLineNo :: Chunk -> Int -> LineNo
getLineNo (Chunk {lineNumbers}) codeOffset = lineNumbers UA.! codeOffset

getByte :: Chunk -> Int -> Byte
getByte (Chunk {code}) offset = code UA.! offset

-- Read in VM loop — pure, no monad needed  , 0 (1)
getConst :: Chunk -> Int -> Value
getConst (Chunk {constants}) i = constants A.! i
