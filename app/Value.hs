module Value where

import Foreign
import qualified StorableHelper as SH

data Value = DoubleV !Double | BoolV !Bool | NilV
  deriving (Show, Eq)

data ValueTag = DoubleT | BoolT | NilT
  deriving (Enum, Eq)

isTruthy :: Value -> Bool
isTruthy NilV = False
isTruthy (BoolV b) = b
isTruthy _ = True

-- struct layout
offsetTag, endTag, offestPayload, endPayload, structAlign, sizeValue, alignmentPayload :: Int
(offsetTag, endTag) = SH.fieldBounds 0 (undefined :: Int)
(offestPayload, endPayload, alignmentPayload, _) = SH.unionBounds endTag [SH.stDouble, SH.stBool]
structAlign =
  max
    (alignment (undefined :: Int))
    alignmentPayload
sizeValue =
  SH.alignUp endPayload structAlign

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
