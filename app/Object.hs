{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module Object where

import Foreign
import Foreign.C (CSize (CSize), newCStringLen)
import GHC.IO (unsafePerformIO)
import StorableHelper (stInt, (->>), (<<-))
import qualified StorableHelper as SH

data ObjKind = StringK | IntK | FuncK | AnyK

kindTag :: ObjKind -> Word8
kindTag StringK = 0
kindTag IntK = 1
kindTag FuncK = 2
kindTag _ = error "Invalid ObjType"

tagKind :: Word8 -> ObjKind
tagKind 0 = StringK
tagKind 1 = IntK
tagKind 2 = FuncK
tagKind _ = error "Invalid ObjType"

newtype ObjRef (t :: ObjKind) = ObjRef (Ptr ())
  deriving (Show)

type StringRef = ObjRef 'StringK

type AnyObjRef = ObjRef 'AnyK

eraseObj :: ObjRef t -> ObjRef AnyK
eraseObj (ObjRef p) = ObjRef p

-- structs
objectStruct :: SH.Layout
objectStruct =
  SH.StructL
    [ -- type (tag)
      SH.PrimL stInt
    ]

objectBounds, objTypeField :: SH.FieldBounds
(objectBounds, objTypeField) = case SH.computeLayout 0 objectStruct of
  (st, [objTypeF]) -> (st, objTypeF)
  _ -> error "Failed to computeLayout  for Object"

stringObjectStruct :: SH.Layout
stringObjectStruct =
  SH.StructL
    [ objectStruct, -- object header
      SH.PrimL SH.stString, -- chars
      SH.PrimL SH.stSize -- length
    ]

stringObjectBounds, objHeaderField, lengthField, charsField :: SH.FieldBounds
(stringObjectBounds, objHeaderField, charsField, lengthField) = case SH.computeLayout 0 stringObjectStruct of
  (st, [objF, charsF, lengthF]) -> (st, objF, charsF, lengthF)
  _ -> error "Failed to computeLayout  for stringObject"

-- ObjHeader Medthos . object headers should always start at 0
peekObjType :: ObjRef t -> IO ObjKind
peekObjType (ObjRef ptr) = do
  tag <- ptr ->> objTypeField :: IO Word8
  pure $ tagKind tag

pokeObjType :: ObjRef t -> ObjKind -> IO ()
pokeObjType (ObjRef ptr) kind = do
  ptr <<- (objTypeField, kindTag kind)

-- constructors

toVoidPtr :: Ptr a -> Ptr ()
toVoidPtr = castPtr

{-# NOINLINE newStringObj #-}
newStringObj :: String -> StringRef
newStringObj string = unsafePerformIO $ do
  (chars, len) <- newCStringLen string

  strobj <- mallocBytes $ SH.getSize stringObjectBounds :: IO (Ptr ())
  -- write header
  pokeObjType (ObjRef (castPtr strobj)) StringK
  -- write data
  strobj <<- (charsField, chars)
  strobj <<- (lengthField, fromIntegral len :: CSize)
  pure (ObjRef $ toVoidPtr strobj)

referenceEq :: ObjRef t -> ObjRef t -> Bool
referenceEq (ObjRef a) (ObjRef b) = a == b

-- instance Eq StringObj where
--   ObjRef ptrA == ObjRef ptrB = unsafePerformIO $ do
--     charsA <- ptrA ->> charsField :: IO CString
--     charsB <- ptrB ->> charsField :: IO CString
--     sizeA <- ptrA ->> lengthField :: IO CSize
--     sizeB <- ptrB ->> lengthField :: IO CSize
--
--     pure (sizeA == sizeB)

instance Eq (ObjRef t) where
  objA == objB = referenceEq objA objB
