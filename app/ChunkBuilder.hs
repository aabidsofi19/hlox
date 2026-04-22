{-# LANGUAGE BangPatterns #-}

module ChunkBuilder where

import Chunks (Chunk)
import qualified Chunks
import qualified Chunks as C
import qualified Chunks as Chunsk
import Data.Array as A
import Data.Array.Unboxed as UA
import Data.Function ((&))
import qualified Data.Vector as V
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

writeBytes :: Chunks.OpCode -> Chunks.Byte -> Chunks.LineNo -> ChunkBuilder -> ChunkBuilder
writeBytes opcode byte lineno cb =
  writeOpCode opcode lineno cb
    & writeByte byte lineno

-- special intruction helpers

writeConstant :: Value.Value -> Chunks.LineNo -> ChunkBuilder -> ChunkBuilder
writeConstant value line builder =
  addConstant value builder
    & (\(b, idx) -> writeBytes C.OpConstant (fromIntegral idx) line b)

writeDefineGlobalIdentifier :: Chunks.ConstantIndex -> Chunks.LineNo -> ChunkBuilder -> ChunkBuilder
writeDefineGlobalIdentifier cIndx = writeBytes Chunks.OpDefineGlobal (fromIntegral cIndx)

-- freeze when done compiling
buildChunk :: ChunkBuilder -> Chunks.Chunk
buildChunk (ChunkBuilder {constants, lineNumbers, code}) =
  let constants' = V.fromList (reverse constants)
      lines' = UA.listArray (0, (length lineNumbers) - 1) (reverse lineNumbers)
      code' = UA.listArray (0, (length code) - 1) (reverse code)
      chunk = Chunks.Chunk {Chunks.lineNumbers = lines', Chunks.constants = constants', Chunks.code = code'}
   in chunk
