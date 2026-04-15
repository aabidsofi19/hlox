{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module StorableHelper where

import Data.Proxy
import Foreign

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

storableSize :: StorableType -> Int
storableSize (StorableType (_ :: Proxy a)) =
  sizeOf (undefined :: a)

storableAlign :: StorableType -> Int
storableAlign (StorableType (_ :: Proxy a)) =
  alignment (undefined :: a)

stInt :: StorableType
stInt = StorableType (Proxy @Int)

stBool :: StorableType
stBool = StorableType (Proxy @Bool)

stDouble :: StorableType
stDouble = StorableType (Proxy @Double)

stUnion :: StorableType
stUnion = StorableType (Proxy @Union)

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

computeUnion :: [StorableType] -> (Size, Alignment)
computeUnion types =
  let sizeUnion = maximum (map storableSize types)
      alignmentUnion = maximum (map storableAlign types)
   in (sizeUnion, alignmentUnion)

unionBounds :: Int -> [StorableType] -> (Int, Int, Alignment, Size)
unionBounds offset types =
  let (sizeUnion, alignmentUnion) = computeUnion types
      start = alignUp offset alignmentUnion
      end = start + sizeUnion
   in (start, end, alignmentUnion, sizeUnion)

newtype Union = Union [StorableType]

instance Storable Union where
  sizeOf (Union types) =
    let (_, _, _, sizeUnion) = unionBounds 0 types
     in sizeUnion

  alignment (Union types) =
    let (_, _, alignmentUnion, _) = unionBounds 0 types
     in alignmentUnion

  peek _ = do
    error "Peek is not supported for standalone union"

  poke _ _ = do
    error "Poke is not supported for standalone union"

newtype Struct = Struct [StorableType]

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
      structBound = (offset, structSize, structAlign, structSize)
   in (structBound, fieldBounds')

-- bounds are in reverse . fields are in order
getStructFieldBounds :: Int -> [Layout] -> [FieldBounds] -> (Int, [FieldBounds])
getStructFieldBounds end [] bounds = (end, reverse bounds)
getStructFieldBounds offset (field : fields) bounds =
  let (bound, _) = computeLayout offset field
      end = getEnd bound
   in getStructFieldBounds end fields (bound : bounds)
