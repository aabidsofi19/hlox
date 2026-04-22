module Debug where

import Chunks as C
import Data.Array as A
import qualified Data.Array.IO as IA
import Data.Array.Unboxed as UA
import qualified Data.Vector as V
import Text.Printf
import qualified Value

debugTraceExecution = True

debug :: IO a -> IO ()
debug io
  | debugTraceExecution = do
      io
      return ()
  | otherwise = pure ()

disassembleChunk :: C.Chunk -> String -> IO ()
disassembleChunk chunk name = do
  putStrLn $ "== " ++ name ++ " =="

  putStrLn "Offset LineNo     OpCode            Operand1  Operand2"
  disassembleChunk' chunk 0

disassembleChunk' :: C.Chunk -> Int -> IO ()
disassembleChunk' chunk@(C.Chunk {code}) offset
  | offset >= length code = return ()
  | otherwise = do
      newOffset <- disassembleInstruction chunk offset
      disassembleChunk' chunk newOffset

type DisassembleInstruction = C.Chunk -> Int -> OpCode -> IO (Int)

-- OpConstant
disassembleConstantInstruction :: DisassembleInstruction
disassembleConstantInstruction chunk@(C.Chunk {code, lineNumbers, constants}) offset op = do
  let cIndex = code UA.! (offset + 1)
  let value = constants V.! (fromIntegral cIndex)
  (printf "%-16s   <%s>\n" (show op) (show value))
  return (offset + 2)

disassembleSimpleInstruction :: DisassembleInstruction
disassembleSimpleInstruction chunk offset opcode = do
  putStrLn (show opcode)
  return (offset + 1)

disassembleInstruction :: C.Chunk -> Int -> IO (Int)
disassembleInstruction chunk@(C.Chunk {code, lineNumbers}) offset = do
  let opcodeByte = code UA.! offset
  let opcode = C.byteToOpcode opcodeByte
  let lineNo = C.getLineNo chunk offset
  printf "%06d %-10d " offset lineNo

  case opcode of
    C.OpConstant -> disassembleConstantInstruction chunk offset opcode
    C.OpGetGlobal -> disassembleConstantInstruction chunk offset opcode
    C.OpDefineGlobal -> disassembleConstantInstruction chunk offset opcode
    _ -> disassembleSimpleInstruction chunk offset opcode

debugStack :: IA.IOArray Int Value.Value -> Int -> IO ()
debugStack stack hi = do
  putStr "Stack: ["
  loop 0 hi
  putStrLn "] "
  where
    loop idx hi
      | idx > hi = pure ()
      | otherwise = do
          v <- IA.readArray stack idx
          putStr $ (show v) ++ " "

          loop (idx + 1) hi
