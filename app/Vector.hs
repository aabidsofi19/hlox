module Vector where

import Foreign
import Foreign.C.Types
import Foreign.Marshal.Alloc
import Foreign.Marshal.Array

data Vector a = Vector
  { arr :: Ptr a,
    size :: Int,
    capacity :: Int
  }

initialCapacity :: Int
initialCapacity = 100000000

init :: (Storable a) => IO (Vector a)
init = do
  ptr <- mallocArray initialCapacity
  return Vector {arr = ptr, size = 0, capacity = initialCapacity}

grow :: (Storable a) => Vector a -> IO (Vector a)
grow vector@(Vector arr size capacity) = do
  ptr <- reallocArray arr newCapacity
  return vector {arr = ptr, capacity = newCapacity}
  where
    newCapacity = if capacity < 8 then 8 else (capacity * 2)

push :: (Storable a) => Vector a -> a -> IO (Vector a)
push vector@(Vector arr size capacity) value
  | capacity > size = do
      --   write byte at size
      pokeElemOff arr size value

      -- increase size and return vector
      return vector {size = size + 1}
  | otherwise = do
      resizedVector <- grow vector
      push resizedVector value

freeVector :: Vector a -> IO ()
freeVector v = free (arr v)

unsafePtr :: Vector a -> Ptr a
unsafePtr = arr

-- get an item at an index
! :: (Storable a) => Vector a -> Int ->  a
! vector@(Vector arr size _) index
  | index < 0 = ! vector (size + index)
  | index >= (size) = error "IndexError: vector index out of bounds"
  | otherwise = do unsafePerformIO (peekElemOff arr index)


-- update an item at an index
writeAt :: Storable a => Vector a -> Int -> a -> IO ()
writeAt (Vector arr size _) i val = do
  let !idx = if i < 0 then size + i else i
  if idx < 0 || idx >= size
     then error "IndexError: vector index out of bounds"
     else pokeElemOff arr idx val


instance Show (Vector a) where
  show v =
    "Vector { size = "
      ++ show (size v)
      ++ ", capacity = "
      ++ show (capacity v)
      ++ " }"

printVector :: (Show a, Storable a) => Vector a -> IO ()
printVector vector = do
  putStr $ (show vector) ++ " ["
  printVector' vector 0
  putStr " ]"

printVector' :: (Show a, Storable a) => Vector a -> Int -> IO ()
printVector' vector@(Vector arr size _) index
  | index == size = return ()
  | otherwise = do
      value <- peekElemOff arr index
      putStr (' ' : (show value))
      printVector' vector (index + 1)

testVector :: IO ()
testVector = do
  v <- Vector.init :: IO (Vector Int)
  v <- push v 1
  v <- push v 2

  printVector v

  freeVector v
