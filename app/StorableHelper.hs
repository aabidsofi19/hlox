{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module StorableHelper where

import Data.Proxy
import Foreign
import Foreign.C

foreign import ccall unsafe "string.h memcmp"
  c_memcmp :: Ptr a -> Ptr a -> CSize -> IO CInt

alignUp :: Int -> Int -> Int
alignUp offset align =
  ((offset + align - 1) `div` align) * align

type Alignment = Int

type Size = Int

type Bounds = (Int, Int, Alignment, Size)

type FieldBounds = Bounds

getAlign :: Bounds -> Alignment
getAlign (_, _, a, _) = a

getSize :: Bounds -> Size
getSize (_, _, _, size) = size

getStart :: Bounds -> Int
getStart (start, _, _, _) = start

getEnd :: Bounds -> Int
getEnd (_, e, _, _) = e

data StorableType where
  StorableType :: (Storable a) => Proxy a -> StorableType

stInt :: StorableType
stInt = StorableType (Proxy @Int64)

stSize :: StorableType
stSize = StorableType (Proxy @CSize)

stBool :: StorableType
stBool = StorableType (Proxy @CBool)

stDouble :: StorableType
stDouble = StorableType (Proxy @CDouble)

stVoidPtr :: StorableType
stVoidPtr = StorableType (Proxy @(Ptr ()))

stString :: StorableType
stString = StorableType (Proxy @(CString))

-- storable = StorableType (Proxy @a)

fieldBoundsValue :: (Storable a) => Int -> a -> (Int, Int)
fieldBoundsValue offset value =
  let offsetV = alignUp offset (alignment value)
      end = offsetV + sizeOf value
   in (offsetV, end)

fieldBoundsFrom :: Int -> StorableType -> FieldBounds
fieldBoundsFrom offset (StorableType (_ :: Proxy a)) =
  let fieldAlignment = alignment (undefined :: a)
      fieldSize = sizeOf (undefined :: a)
      start = alignUp offset fieldAlignment
      end = start + fieldSize
   in (start, end, fieldAlignment, fieldSize)

data Layout
  = PrimL StorableType
  | StructL [Layout]
  | UnionL [Layout]

type ComputedLayoutBounds = (Bounds, [FieldBounds])

getLayoutBounds :: ComputedLayoutBounds -> Bounds
getLayoutBounds (b, _) = b

computeLayout :: Int -> Layout -> ComputedLayoutBounds
computeLayout offset (PrimL storable) =
  let b = fieldBoundsFrom offset storable
   in (b, [])
computeLayout offset (UnionL layouts) =
  let layoutBounds = map (computeLayout offset) layouts
      unionAlign = maximum (map (getAlign . getLayoutBounds) layoutBounds)
      unionSize = maximum (map (getSize . getLayoutBounds) layoutBounds)
      unionEnd = offset + unionSize
   in ((offset, unionEnd, unionAlign, unionSize), [])
computeLayout offset (StructL fields) =
  let (structEnd, fieldBounds') = getStructFieldBounds offset fields []
      structAlign = maximum $ map getAlign fieldBounds'
      structSize = alignUp structEnd structAlign
      structBound = (offset, structEnd, structAlign, structSize)
   in (structBound, fieldBounds')

-- bounds are in reverse . fields are in order
getStructFieldBounds :: Int -> [Layout] -> [FieldBounds] -> (Int, [FieldBounds])
getStructFieldBounds end [] bounds = (end, reverse bounds)
getStructFieldBounds offset (field : fields) bounds =
  let (bound, _) = computeLayout offset field
      end = getEnd bound
   in getStructFieldBounds end fields (bound : bounds)

peekField :: (Storable b) => Ptr a -> FieldBounds -> IO b
peekField ptr bounds =
  peekByteOff ptr (getStart bounds)

pokeField :: (Storable b) => Ptr a -> (FieldBounds, b) -> IO ()
pokeField ptr (bounds, value) =
  pokeByteOff ptr (getStart bounds) value

(->>) :: (Storable b) => Ptr a -> FieldBounds -> IO b
(->>) = peekField

(<<-) :: (Storable b) => Ptr a -> (FieldBounds, b) -> IO ()
ptr <<- (field, value) = pokeField ptr (field, value)

infix 8 <<-

infixl 8 ->>
