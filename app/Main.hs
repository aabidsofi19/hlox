import qualified ChunkBuilder
import Chunks (evaluateChunk)
import qualified Chunks
import Data.Function ((&))
import Debug (disassembleChunk)
import Lexer (scanTokens)
import Object (Heap, freeHeap, initHeap)
import qualified Parser
import System.CPUTime
import System.Environment (getArgs)
import System.IO (hFlush, stdout)
import qualified Value
import qualified Vm

prettyPrintErrors :: String -> [String] -> IO ()
prettyPrintErrors title errors = do
  putStrLn title

  printErrors errors
  where
    printErrors :: [String] -> IO ()
    printErrors [] = pure ()
    printErrors (err : xs) = do
      putStrLn err
      printErrors xs

run :: [Char] -> IO ()
run code =
  do
    startTime <- getCPUTime
    heap <- initHeap

    let tokensRes = scanTokens code

    done <- case tokensRes of
      Left errs -> prettyPrintErrors "" errs
      Right tokens -> do
        -- print tokens
        compileRes <- Parser.parse tokens heap

        case compileRes of
          ([], chunk) -> do
            evaluateChunk chunk
            vmStartTime <- getCPUTime

            let diff = fromIntegral (vmStartTime - startTime) / (1e9) -- in ms
            putStrLn $ "CPU time in Compilation: " ++ show diff ++ " ms"

            disassembleChunk chunk "disassembled chunk"
            putStrLn "Interpretting \n"
            result <- Vm.interpret chunk heap

            end <- getCPUTime
            let diff = fromIntegral (end - vmStartTime) / (1e9) -- in ms
            putStrLn $ "CPU time in Vm: " ++ show diff ++ " ms"

            case result of
              Vm.InterpretDone -> print result
              Vm.InterpretOk -> print result
              _ -> do
                disassembleChunk chunk "disassembled chunk"
                print result
          (errors, _) -> do
            prettyPrintErrors "" errors
    -- cleanup
    freeHeap heap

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
      heap <- initHeap
      res <- Vm.interpret chunk heap
      print res
      return ()
    [fileName] -> runFile fileName
    _ -> putStrLn "Usage: hlox [script]"
