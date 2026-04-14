{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module StorableHelper where

import Data.Proxy
import Foreign
import GHC.Generics

alignUp :: Int -> Int -> Int
alignUp offset align =
  ((offset + align - 1) `div` align) * align

type Alignment = Int

type Size = Int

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

-- storable = StorableType (Proxy @a)

fieldBounds :: (Storable a) => Int -> a -> (Int, Int)
fieldBounds offset value =
  let offsetV = alignUp offset (alignment value)
      end = offsetV + sizeOf value
   in (offsetV, end)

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
