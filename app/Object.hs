{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module Object where

import Foreign
import Foreign.C (CChar (CChar), CSize (CSize), CString, newCStringLen, peekCString)
import GHC.IO (unsafePerformIO)
import StorableHelper (stInt, (->>), (<<-))
import qualified StorableHelper as SH

data ObjKind = StringK | IntK | FuncK | AnyK deriving (Show)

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

type StringRef = ObjRef StringK

type AnyObjRef = ObjRef AnyK

eraseObj :: ObjRef t -> ObjRef AnyK
eraseObj (ObjRef p) = ObjRef p

unsafeToStringRef :: ObjRef AnyK -> ObjRef StringK
unsafeToStringRef (ObjRef p) = ObjRef p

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

peekLength :: StringRef -> Int
peekLength (ObjRef ptr) = unsafePerformIO $ ptr ->> lengthField

referenceEq :: ObjRef t -> ObjRef t -> Bool
referenceEq (ObjRef a) (ObjRef b) = a == b

stringEqls :: StringRef -> StringRef -> Bool
stringEqls (ObjRef ptrA) (ObjRef ptrB) = unsafePerformIO $ do
  charsA <- ptrA ->> charsField :: IO CString
  charsB <- ptrB ->> charsField :: IO CString
  sizeA <- ptrA ->> lengthField :: IO CSize
  sizeB <- ptrB ->> lengthField :: IO CSize

  if sizeA /= sizeB
    then
      pure False
    else do
      cmp <- SH.c_memcmp charsA charsB sizeA
      pure (cmp == 0)

{-# NOINLINE stringConcat #-}
stringConcat :: StringRef -> StringRef -> StringRef
stringConcat (ObjRef ptrA) (ObjRef ptrB) = unsafePerformIO $ do
  lenA <- ptrA ->> lengthField
  lenB <- ptrB ->> lengthField
  charsA <- ptrA ->> charsField :: IO CString
  charsB <- ptrB ->> charsField :: IO CString

  let newLen = lenA + lenB
  chars <- mallocBytes (newLen + 1) -- + 1 for newline
  copyBytes chars charsA lenA
  copyBytes (chars `plusPtr` lenA) charsB lenB
  pokeByteOff chars newLen (0 :: CChar)

  strPtr <- mallocBytes (SH.getSize stringObjectBounds)
  let strRef = ObjRef strPtr
  pokeObjType strRef StringK
  strPtr <<- (lengthField, newLen)
  strPtr <<- (charsField, chars)
  pure strRef

instance Eq (ObjRef t) where
  objA == objB = referenceEq objA objB

showObj :: ObjRef t -> IO String
showObj obj@(ObjRef ptr) = do
  kind <- peekObjType obj
  case kind of
    StringK -> do
      chars <- ptr ->> charsField
      peekCString chars
    _ -> pure ("ObjRef " ++ show kind)
