module Object where

import Foreign
import Foreign.C (CInt, CSize, CString, newCStringLen)
import GHC.IO (unsafePerformIO)
import StorableHelper (stInt, (->>), (<<-))
import qualified StorableHelper as SH

newtype ObjRef = ObjRef (Ptr ())
  deriving (Show)

newtype StringObj = StringObj ObjRef

data ObjType = StringT
  deriving (Enum)

-- structs
objectStruct :: SH.Layout
objectStruct =
  SH.StructL
    [ -- type (tag)
      SH.PrimL stInt
    ]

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

instance Storable StringObj where
  sizeOf _ = SH.getSize stringObjectBounds
  alignment _ = SH.getAlign stringObjectBounds

  peek ptr = error "Not implemented"

  poke ptr = error "Not implemented"

-- constructors

toVoidPtr :: Ptr a -> Ptr ()
toVoidPtr = castPtr

{-# NOINLINE newStringObj #-}
newStringObj :: String -> StringObj
newStringObj string = unsafePerformIO $ do
  (chars, len) <- newCStringLen string
  strobj <- malloc :: IO (Ptr StringObj)
  strobj <<- (charsField, chars)
  strobj <<- (lengthField, fromIntegral len :: CSize)
  pure (StringObj $ ObjRef $ toVoidPtr strobj)

instance Eq StringObj where
  StringObj (ObjRef ptrA) == StringObj (ObjRef ptrB) = unsafePerformIO $ do
    charsA <- ptrA ->> charsField :: IO CString
    charsB <- ptrB ->> charsField :: IO CString
    sizeA <- ptrA ->> lengthField :: IO CSize
    sizeB <- ptrB ->> lengthField :: IO CSize

    pure (sizeA == sizeB)

instance Eq ObjRef where
  objA == objB = unsafePerformIO $ do
    pure (StringObj objA == StringObj objB)
