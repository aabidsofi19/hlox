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

-- C tagged union layout for Value
--  {
--    tag : int
--    payload : union { double , bool }
--  }
-- offsetTag, endTag, offsetPayload, endPayload, structAlign, sizeValue, alignmentPayload :: Int
-- (offsetTag, endTag) = SH.fieldBounds 0 (undefined :: Int)
-- (offsetPayload, endPayload, alignmentPayload, _) = SH.unionBounds endTag [SH.stDouble, SH.stBool]
-- structAlign =
--   max
--     (alignment (undefined :: Int))
--     alignmentPayload
-- sizeValue =
--   SH.alignUp endPayload structAlign
valueStruct :: SH.Layout
valueStruct =
  SH.StructL
    [ SH.PrimL SH.stInt, -- Tag
      SH.UnionL
        [ -- Payload
          SH.PrimL SH.stDouble,
          SH.PrimL SH.stBool
        ]
    ]

sizeValueS, alignValueS, offsetTag, offsetPayload :: Int
(sizeValueS, alignValueS, offsetTag, offsetPayload) = case SH.computeLayout 0 valueStruct of
  ((_, _, alignS, sizeS), [(sTag, _, _, _), (sPayload, _, _, _)]) -> (sizeS, alignS, sTag, sPayload)
  _ -> error "Invalid struct layout for Value"

instance Storable Value where
  sizeOf _ = sizeValueS

  alignment _ = alignValueS

  peek ptr = do
    putStrLn $ "struct : size " ++ show sizeValueS ++ "alignment  " ++ show alignValueS
    putStrLn $ "tagOffset : " ++ show offsetTag ++ " offsetPayload " ++ show offsetPayload

    tagIdx <- peekByteOff ptr offsetTag :: IO Int
    let tag = toEnum tagIdx :: ValueTag
    case tag of
      DoubleT -> do
        payload <- peekByteOff ptr offsetPayload :: IO Double
        pure (DoubleV payload)
      BoolT -> do
        payload <- peekByteOff ptr offsetPayload :: IO Bool
        pure (BoolV payload)
      NilT -> pure NilV

  poke ptr (DoubleV d) = do
    let tag = fromEnum DoubleT
    pokeByteOff ptr offsetTag tag
    pokeByteOff ptr offsetPayload d
  poke ptr (BoolV d) = do
    let tag = fromEnum BoolT
    pokeByteOff ptr offsetTag tag
    pokeByteOff ptr offsetPayload d
  poke ptr NilV = do
    let tag = fromEnum NilT
    pokeByteOff ptr offsetTag tag
    pokeByteOff ptr offsetPayload (0 :: Word64)
