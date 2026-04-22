module Chunks where

import qualified Data.Array as A
import qualified Data.Array.Unboxed as UA
import qualified Data.Vector as V
import Data.Word
import qualified Value

type LineNo = Int

type ConstantIndex = Int

type Byte = Word8

-- OPCODES
data OpCode
  = OpReturn
  | OpPrint
  | OpPop
  | OpNil -- produce a nil value
  | OpConstant
  | OpDefineGlobal
  | OpGetGlobal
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
    constants :: V.Vector Value.Value
  }
  deriving (Show)

initChunk :: Chunk
initChunk = Chunk {code = UA.listArray (0, 0) [], lineNumbers = UA.listArray (0, 0) [], constants = V.fromList []}

getLineNo :: Chunk -> Int -> LineNo
getLineNo (Chunk {lineNumbers}) codeOffset = lineNumbers UA.! codeOffset

getByte :: Chunk -> Int -> Byte
getByte (Chunk {code}) offset = code UA.! offset

-- Read in VM loop — pure, no monad needed  , 0 (1)
getConst :: Chunk -> Int -> Value.Value
getConst (Chunk {constants}) i = constants V.! i

--- for debuggine
evaluateChunk :: Chunk -> IO ()
evaluateChunk chunk = do
  let sumC = sum (UA.elems (code chunk))
  let sumL = sum (UA.elems (lineNumbers chunk))

  print sumC
  print sumL
