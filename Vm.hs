-- stack

module Vm where

import qualified Chunks as C
import Data.Function ((&))
import qualified Debug
import qualified Value

data Vm = Vm
  { chunk :: C.Chunk,
    ip :: Int,
    stack :: [Value.Value]
  }
  deriving (Show)

data InterpreterResult = InterpretOk | InterpretCompileError | InterpreteRuntimeError
  deriving (Show, Eq)

interpret :: C.Chunk -> IO InterpreterResult
interpret ch = do
  let vm = Vm {chunk = ch, ip = 0, stack = []}
  run vm

pushStack :: Value.Value -> Vm -> Vm
pushStack value vm@(Vm {stack}) = vm {stack = (value : stack)}

popStack :: Vm -> (Vm, Value.Value)
popStack vm@(Vm {stack}) = case stack of
  x : xs -> (vm {stack = xs}, x)
  otherwise -> error "Stack underflow"

readByte :: Vm -> (Vm, C.Byte)
readByte vm@(Vm {chunk, ip}) =
  let byte = C.getByte chunk ip
      ip' = ip + 1
   in (vm {ip = ip'}, byte)

readOpCode :: Vm -> (Vm, C.OpCode)
readOpCode vm =
  let (vm', byte) = readByte vm
   in (vm', C.byteToOpcode byte)

type RunInstruction = Vm -> IO InterpreterResult

constantInstruction :: RunInstruction
constantInstruction vm =
  readByte vm
    & (\(vm', cIndx) -> (vm', C.getConst (chunk vm') (fromIntegral cIndx)))
    & (\(vm', value) -> pushStack value vm')
    & run

negateVal :: Value.Value -> Value.Value
negateVal (Value.DoubleV v) = Value.DoubleV (-v)
negateVal val = error $ "Cant negate value of type" ++ (show val)

factorial :: Double -> Double
factorial 0 = 1
factorial v = v * (factorial (v - 1))

factorialVal :: Value.Value -> Value.Value
factorialVal (Value.DoubleV v) = Value.DoubleV (factorial v)
factorialVal val = error $ "Cant compute factorial for type" ++ (show val)

negationInstruction :: RunInstruction
negationInstruction vm =
  popStack vm
    & (\(vm', val) -> (vm', negateVal val))
    & (\(vm', val) -> pushStack val vm')
    & run

factorialInstruction :: RunInstruction
factorialInstruction vm =
  popStack vm
    & (\(vm', val) -> (vm', factorialVal val))
    & (\(vm', val) -> pushStack val vm')
    & run

binaryOp :: C.OpCode -> Value.Value -> Value.Value -> Value.Value
binaryOp C.OpAdd (Value.DoubleV a) (Value.DoubleV b) = Value.DoubleV (a + b)
binaryOp C.OpSubtract (Value.DoubleV a) (Value.DoubleV b) = Value.DoubleV (a - b)
binaryOp C.OpMultiply (Value.DoubleV a) (Value.DoubleV b) = Value.DoubleV (a * b)
binaryOp C.OpDivide (Value.DoubleV a) (Value.DoubleV b) = Value.DoubleV (a / b)
binaryOp C.OpGreater (Value.DoubleV a) (Value.DoubleV b) = Value.BoolV (a > b)
binaryOp C.OpLess (Value.DoubleV a) (Value.DoubleV b) = Value.BoolV (a < b)
binaryOp C.OpLessEqual (Value.DoubleV a) (Value.DoubleV b) = Value.BoolV (a <= b)
binaryOp C.OpGreaterEqual (Value.DoubleV a) (Value.DoubleV b) = Value.BoolV (a >= b)
binaryOp op a b = error $ "Can perform " ++ (show op) ++ " on " ++ (show a) ++ " and " ++ (show b)

binaryInstruction :: C.OpCode -> RunInstruction
binaryInstruction opcode vm =
  let (vm1, right) = popStack vm
      (vm2, left) = popStack vm1
      res = binaryOp opcode left right
      vm3 = pushStack res vm2
   in run vm3

returnInstruction :: RunInstruction
returnInstruction vm =
  popStack vm
    & \(_, val) -> do
      putStrLn $ "Return " ++ (show val)
      return InterpretOk

run :: Vm -> IO InterpreterResult
run vm@(Vm {ip, chunk, stack}) = do
  let (vm', op) = readOpCode vm

  Debug.debug $ Debug.disassembleInstruction chunk ip
  Debug.debug $ putStrLn $ "Stack: " ++ (show stack) ++ "\n"

  case op of
    C.OpReturn -> returnInstruction vm'
    C.OpConstant -> constantInstruction vm'
    C.OpNegate -> negationInstruction vm'
    C.OpFactorial -> factorialInstruction vm'
    op | C.isBinaryOp op -> binaryInstruction op vm'
    _ -> do
      putStrLn $ "Unknown op " ++ (show op)
      return InterpreteRuntimeError
