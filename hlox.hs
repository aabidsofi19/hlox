import qualified ChunkBuilder
import qualified Chunks
import Data.Function ((&))
import Debug (disassembleChunk)
import Lexer (scanTokens)
import qualified Parser
import System.Environment (getArgs)
import System.IO (hFlush, stdout)
import qualified Value
import qualified Vm

run :: [Char] -> IO ()
run code =
  let scanResult = scanTokens code
   in case scanResult of
        Right tokens -> do
          putStrLn "Parsed Code "
          print tokens
          putStrLn "Emitting ByteCode"
          let chunk = Parser.parse tokens
          disassembleChunk chunk "disassembled chunk"
          putStrLn "Running code"
          result <- Vm.interpret chunk
          print result
        Left errors -> do
          putStrLn "== Syntax Errors =="
          print errors

repl :: IO ()
repl = do
  putStr ">"
  hFlush stdout
  code <- getLine
  run code
  -- putStrLn "running"
  repl

runFile :: [Char] -> IO ()
runFile fileName = do
  code <- readFile fileName
  run code

testChunk :: Chunks.Chunk
testChunk =
  ChunkBuilder.initBuilder
    -- negate
    & ChunkBuilder.writeConstant (Value.DoubleV 2) 1
    & ChunkBuilder.writeOpCode (Chunks.OpNegate) 1
    -- add
    & ChunkBuilder.writeConstant (Value.DoubleV 3) 2
    & ChunkBuilder.writeConstant (Value.DoubleV 4) 2
    & ChunkBuilder.writeOpCode (Chunks.OpAdd) 2
    -- substract
    & ChunkBuilder.writeConstant (Value.DoubleV 5) 3
    & ChunkBuilder.writeConstant (Value.DoubleV 3) 3
    & ChunkBuilder.writeOpCode (Chunks.OpSubtract) 3
    -- multiply
    & ChunkBuilder.writeConstant (Value.DoubleV 100) 4
    & ChunkBuilder.writeConstant (Value.DoubleV 10) 4
    & ChunkBuilder.writeOpCode (Chunks.OpMultiply) 4
    -- div
    & ChunkBuilder.writeConstant (Value.DoubleV 5) 5
    & ChunkBuilder.writeConstant (Value.DoubleV 3) 5
    & ChunkBuilder.writeOpCode (Chunks.OpDivide) 5
    -- return
    & ChunkBuilder.writeOpCode (Chunks.OpReturn) 6
    & ChunkBuilder.buildChunk

main :: IO ()
main = do
  args <- getArgs

  case args of
    [] -> repl
    ["test"] -> do
      let chunk = testChunk
      disassembleChunk chunk "Test"
      putStrLn "\nRunnning Vm"
      res <- Vm.interpret chunk
      print res
      return ()
    [fileName] -> runFile fileName
    _ -> putStrLn "Usage: hlox [script]"
