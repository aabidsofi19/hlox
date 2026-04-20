-- stack

module Vm where

import qualified Chunks as C
import Data.IORef
-- import qualified Data.Vector.Storable as SV
import qualified Data.Vector.Storable.Mutable as MVS
import qualified Debug
import GHC.IO (unsafePerformIO)
import qualified Object as Obj
import qualified Value

maxStackSize :: Int
maxStackSize = 256

data Vm = Vm
  { chunk :: C.Chunk,
    ipRef :: IORef Int,
    stack :: MVS.IOVector Value.Value,
    stackTop :: IORef Int,
    heap :: Obj.Heap
  }

initVm :: C.Chunk -> Obj.Heap -> IO Vm
initVm chunk heap = do
  ipRef <- newIORef 0
  stackArr <- MVS.new maxStackSize
  top <- newIORef 0
  pure $ Vm chunk ipRef stackArr top heap

pushStack :: Value.Value -> Vm -> IO ()
pushStack value vm = do
  top <- readIORef (stackTop vm)

  if maxStackSize < top
    then error "Stack Overflow"
    else do
      MVS.write (stack vm) top value
      writeIORef (stackTop vm) (top + 1)

popStack :: Vm -> IO Value.Value
popStack vm@(Vm {stack}) = do
  top <- readIORef (stackTop vm)

  if top == 0
    then error "Stack underflow"
    else do
      writeIORef (stackTop vm) (top - 1)
      MVS.read stack (top - 1)

data InterpreterResult = InterpretDone | InterpretOk | InterpretCompileError | InterpreteRuntimeError
  deriving (Show, Eq)

interpret :: C.Chunk -> Obj.Heap -> IO InterpreterResult
interpret ch heap = do
  vm <- initVm ch heap
  run vm

run :: Vm -> IO InterpreterResult
run vm = do
  ip <- readIORef (ipRef vm)
  op <- readOpCode vm

  Debug.debug $ Debug.disassembleInstruction (chunk vm) ip

  res <- runInstruction op vm
  case res of
    InterpretOk -> run vm
    InterpretDone -> pure InterpretOk
    _ -> pure res

readByte :: Vm -> IO C.Byte
readByte vm = do
  ip <- readIORef (ipRef vm)
  let byte = C.getByte (chunk vm) ip
  writeIORef (ipRef vm) (ip + 1)
  pure byte

readOpCode :: Vm -> IO C.OpCode
readOpCode vm = do
  byte <- readByte vm
  pure (C.byteToOpcode byte)

type RunInstruction = Vm -> IO InterpreterResult

constantInstruction :: RunInstruction
constantInstruction vm = do
  cIndx <- readByte vm
  let value = C.getConst (chunk vm) (fromIntegral cIndx)
  pushStack value vm
  pure InterpretOk

binaryInstruction :: C.OpCode -> RunInstruction
binaryInstruction opcode vm = do
  right <- popStack vm
  left <- popStack vm
  res <- binaryOp vm opcode left right
  pushStack res vm
  pure InterpretOk

unaryInstruction :: C.OpCode -> RunInstruction
unaryInstruction opcode vm = do
  right <- popStack vm
  let res = unaryOp opcode right
  pushStack res vm
  pure InterpretOk

negationInstruction :: RunInstruction
negationInstruction vm = do
  val <- popStack vm
  let negated = negateVal val
  pushStack negated vm
  pure InterpretOk

factorialInstruction :: RunInstruction
factorialInstruction vm = do
  arg <- popStack vm
  let res = factorialVal arg
  pushStack res vm
  pure InterpretOk

returnInstruction :: RunInstruction
returnInstruction vm = do
  pure InterpretDone

printInstruction :: RunInstruction
printInstruction vm = do
  value <- popStack vm
  Value.printValue value
  pure InterpretOk

popInstruction :: RunInstruction
popInstruction vm = do
  popStack vm
  pure InterpretOk

runInstruction :: C.OpCode -> Vm -> IO InterpreterResult
runInstruction op vm = case op of
  C.OpReturn -> returnInstruction vm
  C.OpConstant -> constantInstruction vm
  C.OpNegate -> negationInstruction vm
  C.OpFactorial -> factorialInstruction vm
  op | C.isBinaryOp op -> binaryInstruction op vm
  C.OpNot -> unaryInstruction op vm
  C.OpPrint -> printInstruction vm
  C.OpPop -> popInstruction vm
  _ -> do
    putStrLn $ "Unknown op " ++ show op
    pure InterpretOk

negateVal :: Value.Value -> Value.Value
negateVal (Value.DoubleV v) = Value.DoubleV (-v)
negateVal val = error $ typeError "Cant negate value of type" ++ show val

factorial :: Double -> Double
factorial 0 = 1
factorial v = v * (factorial (v - 1))

factorialVal :: Value.Value -> Value.Value
factorialVal (Value.DoubleV v) = Value.DoubleV (factorial v)
factorialVal val = error $ typeError "Cant compute factorial for type" ++ (show val)

--

--
binaryOp :: Vm -> C.OpCode -> Value.Value -> Value.Value -> IO Value.Value
binaryOp _ C.OpAdd (Value.DoubleV a) (Value.DoubleV b) = pure $ Value.DoubleV (a + b)
binaryOp _ C.OpSubtract (Value.DoubleV a) (Value.DoubleV b) = pure $ Value.DoubleV (a - b)
binaryOp _ C.OpMultiply (Value.DoubleV a) (Value.DoubleV b) = pure $ Value.DoubleV (a * b)
binaryOp _ C.OpDivide (Value.DoubleV a) (Value.DoubleV b) = pure $ Value.DoubleV (a / b)
binaryOp _ C.OpGreater (Value.DoubleV a) (Value.DoubleV b) = pure $ Value.BoolV (a > b)
binaryOp _ C.OpLess (Value.DoubleV a) (Value.DoubleV b) = pure $ Value.BoolV (a < b)
binaryOp _ C.OpLessEqual (Value.DoubleV a) (Value.DoubleV b) = pure $ Value.BoolV (a <= b)
binaryOp _ C.OpGreaterEqual (Value.DoubleV a) (Value.DoubleV b) = pure $ Value.BoolV (a >= b)
-- Strings equality is value equality while other objects  are compared by reference ( strings are intened no need for this now)
-- binaryOp _ C.OpEqual (Value.ObjV objA) (Value.ObjV objB) = do
--   kindA <- Obj.peekObjType objA
--   kindB <- Obj.peekObjType objB
--   case (kindA, kindB) of
--     (Obj.StringK, Obj.StringK) -> do
--       let areEqual = Obj.stringEqls (Obj.unsafeToStringRef objA) (Obj.unsafeToStringRef objB)
--       pure $ Value.BoolV areEqual
--     _ -> error "Can only compare objects of same type"

-- Addition for ObjRefs is only supported for strings and performs concatanation
binaryOp vm C.OpAdd (Value.ObjV objA) (Value.ObjV objB) = do
  kindA <- Obj.peekObjType objA
  kindB <- Obj.peekObjType objB
  case (kindA, kindB) of
    (Obj.StringK, Obj.StringK) -> do
      let stringRef = Obj.stringConcat (heap vm) (Obj.unsafeToStringRef objA) (Obj.unsafeToStringRef objB)
      pure $ Value.toValue stringRef
    _ -> error "Can only concat strings"
binaryOp _ C.OpEqual a b = pure $ Value.BoolV (a == b)
binaryOp _ op a b = error $ typeError "Cant perform " ++ (show op) ++ " on " ++ (show a) ++ " and " ++ (show b)

unaryOp :: C.OpCode -> Value.Value -> Value.Value
unaryOp C.OpNot a = Value.BoolV (not (Value.isTruthy a))
unaryOp op a = error $ typeError "Cant perform " ++ (show op) ++ " on " ++ (show a)

-- errors

typeError :: String -> String
typeError msg = "TypeError: " ++ msg
