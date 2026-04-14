{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

module ChunkBuilder where

import qualified Chunks
import Data.Array as A
import Data.Array.Unboxed as UA
import Data.Function ((&))
import qualified Data.Vector.Storable as SV
import Data.Word
import qualified Value

-- Chunk Builder
data ChunkBuilder = ChunkBuilder
  { code :: ![Chunks.Byte],
    lineNumbers :: ![Chunks.LineNo],
    constants :: ![Value.Value],
    constantsIdx :: !Int
  }
  deriving (Show)

initBuilder :: ChunkBuilder
initBuilder = ChunkBuilder {code = [], constants = [], lineNumbers = [], constantsIdx = 0}

writeByte :: Chunks.Byte -> Chunks.LineNo -> ChunkBuilder -> ChunkBuilder
writeByte byte lineNo chunk@(ChunkBuilder {lineNumbers, code}) = chunk {code = code', lineNumbers = lines'}
  where
    lines' = lineNo : lineNumbers
    code' = byte : code

addConstant :: Value.Value -> ChunkBuilder -> (ChunkBuilder, Int)
addConstant !val builder@(ChunkBuilder {constants, constantsIdx}) =
  let !constants' = val : constants
      !idx = constantsIdx
   in (builder {constants = constants', constantsIdx = constantsIdx + 1}, idx)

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
  let constants' = SV.fromList (reverse constants)
      lines' = UA.listArray (0, (length lineNumbers) - 1) (reverse lineNumbers)
      code' = UA.listArray (0, (length code) - 1) (reverse code)
      chunk = Chunks.Chunk {Chunks.lineNumbers = lines', Chunks.constants = constants', Chunks.code = code'}
   in chunk
