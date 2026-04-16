module Heap where

import Control.Monad.ST
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.STRef
import qualified Data.Vector.Mutable as MV
import qualified Object as Obj

newtype Heap = Heap
  { objects :: IORef (Maybe Obj.AnyObjRef)
  }

initHeap :: IO Heap
initHeap = do
  head <- newIORef Nothing
  pure Heap {objects = head}

-- Return type must be ST s ObjRef, not ObjRef (it's a monadic action)
pushObj :: Heap -> Obj.ObjRef a -> IO ()
pushObj heap obj = do
  head <- readIORef (objects heap)
  Obj.pokeObjNext obj head
  writeIORef (objects heap) (Just $ Obj.eraseObj obj)
  pure ()

freeHeap :: Heap -> IO ()
freeHeap heap = do
  head <- readIORef (objects heap)
  case head of
    Nothing -> pure ()
    Just objRef -> do
      next <- Obj.peekObjNext objRef
      writeIORef (objects heap) next
      Obj.freeObj objRef
      freeHeap heap
