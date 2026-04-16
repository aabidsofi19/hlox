module Value where

import Foreign
import Foreign.C (CSize)
import qualified Object as Obj
import StorableHelper ((->>), (<<-))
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
valueStructLayout :: SH.Layout
valueStructLayout =
  SH.StructL
    [ SH.PrimL SH.stSize, -- Tag
      SH.UnionL
        [ -- Payload
          SH.PrimL SH.stDouble, -- number
          SH.PrimL SH.stBool, -- boolean
          SH.PrimL SH.stVoidPtr -- objectReference
        ]
    ]

valueStruct, tagF, payloadF :: SH.Field
(valueStruct, tagF, payloadF) = case SH.computeLayout (SH.Offset 0) valueStructLayout of
  (struct, [tag, payload]) -> (struct, tag, payload)
  _ -> error "Invalid struct layout for Value"

instance Storable Value where
  sizeOf _ = SH.getSize valueStruct

  alignment _ = SH.getAlignment valueStruct

  peek ptr = do
    -- putStrLn $ "struct : size " ++ show sizeValueS ++ " alignment  " ++ show alignValueS
    -- putStrLn $ "tagOffset : " ++ show offsetTag ++ " offsetPayload " ++ show offsetPayload

    tagIdx <- ptr ->> tagF :: IO CSize
    let tag = toEnum $ fromIntegral tagIdx :: ValueTag
    case tag of
      DoubleT -> do
        payload <- ptr ->> payloadF :: IO Double
        pure (DoubleV payload)
      BoolT -> do
        payload <- ptr ->> payloadF :: IO Bool
        pure (BoolV payload)
      NilT -> pure NilV
      ObjT -> do
        payload <- ptr ->> payloadF :: IO (Ptr ())
        pure (ObjV (Obj.ObjRef payload))

  poke ptr (DoubleV d) = do
    let tag = fromEnum DoubleT
    ptr <<- (tagF, tag)
    ptr <<- (payloadF, d)
  poke ptr (BoolV d) = do
    let tag = fromEnum BoolT
    ptr <<- (tagF, tag)
    ptr <<- (payloadF, d)
  poke ptr NilV = do
    let tag = fromEnum NilT
    ptr <<- (tagF, tag)
    ptr <<- (payloadF, 0 :: Word64)
  poke ptr (ObjV (Obj.ObjRef objPtr)) = do
    ptr <<- (tagF, fromEnum ObjT)
    ptr <<- (payloadF, objPtr)
