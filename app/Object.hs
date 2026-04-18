{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module Object where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Proxy (Proxy (Proxy))
import Foreign
import Foreign.C (CChar (CChar), CSize (CSize), CString, newCStringLen, peekCString)
import GHC.IO (unsafePerformIO)
import HashTable (HashTable (HashTable))
import qualified HashTable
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

data Heap = Heap
  { objects :: IORef (Maybe AnyObjRef),
    strings :: HashTable.HashTable StringRef Bool -- interned strings
  }

initHeap :: IO Heap
initHeap = do
  head <- newIORef Nothing
  strings <- HashTable.initTable 200 nullStringRef False True
  pure Heap {objects = head, strings = strings}

-- Return type must be ST s ObjRef, not ObjRef (it's a monadic action)
pushObj :: Heap -> ObjRef a -> IO ()
pushObj heap obj = do
  head <- readIORef (objects heap)
  pokeObjNext obj head
  writeIORef (objects heap) (Just $ eraseObj obj)
  pure ()

freeHeap :: Heap -> IO ()
freeHeap heap = do
  head <- readIORef (objects heap)
  case head of
    Nothing -> pure ()
    Just objRef -> do
      next <- peekObjNext objRef
      writeIORef (objects heap) next
      freeObj objRef
      freeHeap heap

nullObjRef :: ObjRef t
nullObjRef = ObjRef nullPtr

instance Storable (ObjRef t) where
  sizeOf _ = sizeOf (undefined :: Ptr ())
  alignment _ = alignment (undefined :: Ptr ())
  peek ptr = do
    p <- peek (castPtr ptr :: Ptr (Ptr ()))
    pure $ ObjRef p
  poke ptr (ObjRef p) = do
    poke (castPtr ptr :: Ptr (Ptr ())) p

type StringRef = ObjRef StringK

nullStringRef :: StringRef
nullStringRef = nullObjRef

type AnyObjRef = ObjRef AnyK

eraseObj :: ObjRef t -> ObjRef AnyK
eraseObj (ObjRef p) = ObjRef p

unsafeToStringRef :: ObjRef AnyK -> ObjRef StringK
unsafeToStringRef (ObjRef p) = ObjRef p

-- structs
objectStructLayout :: SH.Layout
objectStructLayout =
  SH.StructL
    [ -- type (tag)
      SH.PrimL stInt,
      SH.PrimL SH.stVoidPtr
    ]

objectBounds, objTypeField :: SH.Field
(objectBounds, objTypeField, objNextField) = case SH.computeLayout (SH.Offset 0) objectStructLayout of
  (st, [objTypeF, objNextF]) -> (st, objTypeF, objNextF)
  _ -> error "Failed to computeLayout  for Object"

stringObjectStruct :: SH.Layout
stringObjectStruct =
  SH.StructL
    [ objectStructLayout, -- object header
      SH.PrimL SH.stString, -- chars
      SH.PrimL SH.stSize, -- length
      SH.PrimL SH.stWord32 -- hash
    ]

stringObjectBounds, objHeaderField, lengthField, charsField, hashField :: SH.Field
(stringObjectBounds, objHeaderField, charsField, lengthField, hashField) = case SH.computeLayout (SH.Offset 0) stringObjectStruct of
  (st, [objF, charsF, lengthF, hashF]) -> (st, objF, charsF, lengthF, hashF)
  _ -> error "Failed to computeLayout  for stringObject"

-- ObjHeader Medthos . object headers should always start at 0
peekObjType :: ObjRef t -> IO ObjKind
peekObjType (ObjRef ptr) = do
  tag <- ptr ->> objTypeField :: IO Word8
  pure $ tagKind tag

pokeObjType :: ObjRef t -> ObjKind -> IO ()
pokeObjType (ObjRef ptr) kind = do
  ptr <<- (objTypeField, kindTag kind)

peekObjNext :: ObjRef a -> IO (Maybe AnyObjRef)
peekObjNext (ObjRef ptr) = do
  next <- ptr ->> objNextField
  if next == nullPtr
    then pure Nothing
    else pure $ Just (ObjRef next)

pokeObjNext :: ObjRef a -> Maybe (ObjRef b) -> IO ()
pokeObjNext (ObjRef ptr) mbNext =
  case mbNext of
    Nothing -> ptr <<- (objNextField, nullPtr)
    Just (ObjRef next) -> ptr <<- (objNextField, next)

allocateObject :: Heap -> Int -> ObjKind -> IO (ObjRef t)
allocateObject heap size kind = do
  ptr <- mallocBytes size
  let objRef = ObjRef ptr
  pokeObjType objRef kind
  pokeObjNext objRef Nothing
  -- push to heap
  pushObj heap objRef
  pure objRef

-- constructors

toVoidPtr :: Ptr a -> Ptr ()
toVoidPtr = castPtr

type Hash = Word32

{-# NOINLINE newStringObj #-}
newStringObj :: Heap -> String -> StringRef
newStringObj heap string = unsafePerformIO $ do
  (chars, len) <- newCStringLen string
  takeString heap chars len

-- takes ownership of the chars
takeString :: Heap -> CString -> Int -> IO StringRef
takeString heap chars len = do
  let hash = hashString chars len
  let hashInt = fromIntegral hash :: Int

  -- check if already interned
  (_, entry) <- HashTable.findEntry_ chars hashInt (stringValueEq_ hashInt len) (strings heap)
  if HashTable.isNilEntry entry (strings heap)
    then do
      -- if not found then intern
      strRef <- allocateString heap chars len hash
      HashTable.tableSet strRef True (strings heap)
      pure strRef
    else do
      -- else return the interned ref and cleanup chars
      free chars -- clean up chars mem as we take the ownership . else we will leak memory
      pure $ HashTable.entryKey entry -- return interned and free chars

allocateString :: Heap -> CString -> Int -> Hash -> IO StringRef
allocateString heap@(Heap {strings}) chars len hash = do
  strobj@(ObjRef ptr) <- allocateObject heap (SH.getSize stringObjectBounds) StringK

  -- write data
  ptr <<- (charsField, chars)
  ptr <<- (lengthField, fromIntegral len :: CSize)
  ptr <<- (hashField, hash)

  pure strobj

peekLength :: StringRef -> Int
peekLength (ObjRef ptr) = unsafePerformIO $ ptr ->> lengthField

peekChars :: StringRef -> CString
peekChars (ObjRef ptr) = unsafePerformIO $ ptr ->> charsField

peekHash :: StringRef -> Int
peekHash (ObjRef ptr) = unsafePerformIO $ ptr ->> hashField

referenceEq :: ObjRef t -> ObjRef t -> Bool
referenceEq (ObjRef a) (ObjRef b) = a == b

stringValueEq :: StringRef -> StringRef -> Bool
stringValueEq strA strB = stringValueEq_ (peekHash strA) (peekLength strA) (peekChars strA) strB

stringValueEq_ :: Int -> Int -> CString -> StringRef -> Bool
stringValueEq_ !hash !len !chars !stringObj =
  peekLength stringObj == len
    && peekHash stringObj == hash
    && cStringEqls len chars (peekChars stringObj)

cStringEqls :: Int -> CString -> CString -> Bool
cStringEqls len charsA charsB = unsafePerformIO $ do
  cmp <- SH.c_memcmp charsA charsB $ fromIntegral len
  pure (cmp == 0)

{-# NOINLINE stringConcat #-}
stringConcat :: Heap -> StringRef -> StringRef -> StringRef
stringConcat heap (ObjRef ptrA) (ObjRef ptrB) = unsafePerformIO $ do
  lenA <- ptrA ->> lengthField
  lenB <- ptrB ->> lengthField
  charsA <- ptrA ->> charsField :: IO CString
  charsB <- ptrB ->> charsField :: IO CString

  let newLen = lenA + lenB
  chars <- mallocBytes (newLen + 1) -- + 1 for newline
  copyBytes chars charsA lenA
  copyBytes (chars `plusPtr` lenA) charsB lenB
  pokeByteOff chars newLen (0 :: CChar)

  takeString heap chars newLen

-- FNV-1a hash function ( fast , crytographically unsafe)
hashString :: CString -> Int -> Hash
hashString chars len = foldl hashChar (2166136261 :: Hash) [0 .. len]
  where
    hashChar :: Hash -> Int -> Hash
    hashChar hash idx = unsafePerformIO $ do
      -- safe because strings are immutable
      char <- peekByteOff chars idx :: IO CChar
      pure ((hash `xor` fromIntegral char) * 16777619)

instance HashTable.Hash (ObjRef t) where
  hash obj@(ObjRef ptr) = unsafePerformIO $ do
    objType <- peekObjType obj
    case objType of
      StringK -> pure $ peekHash (ObjRef ptr)
      _ -> pure $ fromIntegral (ptrToWordPtr ptr)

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

freeObj :: ObjRef t -> IO ()
freeObj obj = pure ()
