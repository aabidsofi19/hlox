module Value where

import Foreign
import Foreign.C (CSize)
import qualified Object as Obj
import qualified StorableHelper as SH

data Value = DoubleV !Double | BoolV !Bool | ObjV !(Obj.AnyObjRef) | NilV
  deriving (Show, Eq)

data ValueTag = DoubleT | BoolT | ObjT | NilT
  deriving (Enum, Eq)

isTruthy :: Value -> Bool
isTruthy NilV = False
isTruthy (BoolV b) = b
isTruthy _ = True

toValue :: Obj.ObjRef t -> Value
toValue = ObjV . Obj.eraseObj

printValue :: Value -> IO ()
printValue value = case value of
  ObjV anyObj -> do
    strRepr <- Obj.showObj anyObj
    print strRepr
  _ -> print value

-- C tagged union layout for Value
valueStruct :: SH.Layout
valueStruct =
  SH.StructL
    [ SH.PrimL SH.stSize, -- Tag
      SH.UnionL
        [ -- Payload
          SH.PrimL SH.stDouble, -- number
          SH.PrimL SH.stBool, -- boolean
          SH.PrimL SH.stVoidPtr -- objectReference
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
    -- putStrLn $ "struct : size " ++ show sizeValueS ++ " alignment  " ++ show alignValueS
    -- putStrLn $ "tagOffset : " ++ show offsetTag ++ " offsetPayload " ++ show offsetPayload

    tagIdx <- peekByteOff ptr offsetTag :: IO CSize
    let tag = toEnum $ fromIntegral tagIdx :: ValueTag
    case tag of
      DoubleT -> do
        payload <- peekByteOff ptr offsetPayload :: IO Double
        pure (DoubleV payload)
      BoolT -> do
        payload <- peekByteOff ptr offsetPayload :: IO Bool
        pure (BoolV payload)
      NilT -> pure NilV
      ObjT -> do
        payload <- peekByteOff ptr offsetPayload :: IO (Ptr ())
        pure (ObjV (Obj.ObjRef payload))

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
  poke ptr (ObjV (Obj.ObjRef objPtr)) = do
    pokeByteOff ptr offsetTag (fromEnum ObjT)
    pokeByteOff ptr offsetPayload objPtr
