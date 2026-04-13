{-# LANGUAGE OverloadedRecordDot #-}

module ChunkBuilder where

import qualified Chunks
import Data.Array as A
import Data.Array.Unboxed as UA
import Data.Function ((&))
import Data.Word
import qualified Value

-- Chunk Builder
data ChunkBuilder = ChunkBuilder
  { code :: [Chunks.Byte],
    lineNumbers :: [Chunks.LineNo],
    constants :: [Value.Value]
  }
  deriving (Show)

initBuilder :: ChunkBuilder
initBuilder = ChunkBuilder {code = [], constants = [], lineNumbers = []}

writeByte :: Chunks.Byte -> Chunks.LineNo -> ChunkBuilder -> ChunkBuilder
writeByte byte lineNo chunk@(ChunkBuilder {lineNumbers, code}) = chunk {code = code', lineNumbers = lines'}
  where
    lines' = lineNo : lineNumbers
    code' = byte : code

addConstant :: Value.Value -> ChunkBuilder -> (ChunkBuilder, Int)
addConstant val builder@(ChunkBuilder {constants}) =
  let constants' = val : constants
   in (builder {constants = constants'}, length constants)

writeOpCode :: Chunks.OpCode -> Chunks.LineNo -> ChunkBuilder -> ChunkBuilder
writeOpCode opcode line builder =
  writeByte (Chunks.opcodeToByte opcode) line builder

writeConstant :: Value.Value -> Chunks.LineNo -> ChunkBuilder -> ChunkBuilder
writeConstant value line builder =
  writeOpCode Chunks.OpConstant line builder
    & addConstant value
    & (\(b, idx) -> writeByte (fromIntegral idx) line b)

-- freeze when done compiling
buildChunk :: ChunkBuilder -> Chunks.Chunk
buildChunk (ChunkBuilder {constants, lineNumbers, code}) =
  let constants' = A.listArray (0, (length constants) - 1) (reverse constants)
      lines' = UA.listArray (0, (length lineNumbers) - 1) (reverse lineNumbers)
      code' = UA.listArray (0, (length code) - 1) (reverse code)
   in Chunks.Chunk {Chunks.lineNumbers = lines', Chunks.constants = constants', Chunks.code = code'}
