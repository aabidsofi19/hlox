{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Value where

import Data.Proxy
import Foreign
import GHC.Generics

data Value = DoubleV Double | BoolV Bool | NilV
  deriving (Show, Generic, Eq)

data ValueTag = DoubleT | BoolT | NilT
  deriving (Enum, Eq)

isTruthy :: Value -> Bool
isTruthy NilV = False
isTruthy (BoolV b) = b
isTruthy _ = True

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

-- struct layout
offsetTag, endTag, offestPayload, endPayload, structAlign, sizeValue, alignmentPayload :: Int
(offsetTag, endTag) = fieldBounds 0 (undefined :: Int)
(offestPayload, endPayload, alignmentPayload, _) = unionBounds endTag [stDouble, stBool]
structAlign =
  max
    (alignment (undefined :: Int))
    alignmentPayload
sizeValue =
  alignUp endPayload structAlign

instance Storable Value where
  sizeOf _ = sizeValue

  alignment _ = structAlign

  peek ptr = do
    tagIdx <- peekByteOff ptr offsetTag :: IO Int
    let tag = toEnum tagIdx :: ValueTag
    case tag of
      DoubleT -> do
        payload <- peekByteOff ptr offestPayload :: IO Double
        pure (DoubleV payload)
      BoolT -> do
        payload <- peekByteOff ptr offestPayload :: IO Bool
        pure (BoolV payload)
      NilT -> pure NilV

  poke ptr (DoubleV d) = do
    let tag = fromEnum DoubleT
    pokeByteOff ptr offsetTag tag
    pokeByteOff ptr offestPayload d
  poke ptr (BoolV d) = do
    let tag = fromEnum BoolT
    pokeByteOff ptr offsetTag tag
    pokeByteOff ptr offestPayload d
  poke ptr NilV = do
    let tag = fromEnum NilT
    pokeByteOff ptr offsetTag tag
    pokeByteOff ptr offestPayload (0 :: Word64)
