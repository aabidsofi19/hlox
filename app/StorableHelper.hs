{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module StorableHelper where

import qualified Data.ByteString as BS
import Data.Coerce (coerce)
import Data.Proxy
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Foreign
import Foreign.C
import Foreign.C.Error (eRANGE)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable (peek)
import GHC.Clock (getMonotonicTime)
import System.IO.Unsafe (unsafePerformIO)

withUTF8CString :: String -> (CString -> IO a) -> IO a
withUTF8CString s =
  BS.useAsCString (TE.encodeUtf8 (T.pack s))

foreign import ccall unsafe "string.h memcmp"
  c_memcmp :: Ptr a -> Ptr a -> CSize -> IO CInt

foreign import ccall unsafe "strtod"
  c_strtod :: CString -> Ptr CString -> IO CDouble

parseDoubleIO :: String -> IO (Maybe Double)
parseDoubleIO input =
  withUTF8CString input $ \cstr ->
    alloca $ \endPtrPtr -> do
      -- call strtod
      result <- c_strtod cstr endPtrPtr

      -- get end pointer
      endPtr <- peek endPtrPtr

      -- detect "no parse"
      if endPtr == cstr
        then pure Nothing
        else do
          rest <- peekCString endPtr
          pure (Just (realToFrac result))

{-# NOINLINE parseDouble #-}
parseDouble :: String -> Maybe Double
parseDouble s = unsafePerformIO (parseDoubleIO s)

alignUp :: Int -> Int -> Int
alignUp offset align =
  ((offset + align - 1) `div` align) * align

newtype Alignment = Alignment Int

newtype Offset = Offset Int

newtype Size = Size Int

data Field = Field
  { sizeF :: {-# UNPACK #-} !Size,
    alignmentF :: {-# UNPACK #-} !Alignment,
    startF :: {-# UNPACK #-} !Offset,
    layoutF :: {-# UNPACK #-} !Layout
  }

getSize :: Field -> Int
getSize = coerce . sizeF

getAlignment :: Field -> Int
getAlignment = coerce . alignmentF

getOffset :: Field -> Int
getOffset = coerce . startF

getEndNonAligned :: Field -> Offset
getEndNonAligned field =
  let (Offset start) = startF field
      (Size size) = sizeF field
   in Offset (start + size)

type Container = Field

data StorableType where
  StorableType :: (Storable a) => Proxy a -> StorableType

stInt :: StorableType
stInt = StorableType (Proxy @Int64)

stSize :: StorableType
stSize = StorableType (Proxy @CSize)

stBool :: StorableType
stBool = StorableType (Proxy @CBool)

stDouble :: StorableType
stDouble = StorableType (Proxy @CDouble)

stVoidPtr :: StorableType
stVoidPtr = StorableType (Proxy @(Ptr ()))

stString :: StorableType
stString = StorableType (Proxy @CString)

stWord32 = StorableType (Proxy @(Word32))

fieldBoundsFrom :: Offset -> StorableType -> Field
fieldBoundsFrom offset@(Offset offsetV) fieldType@(StorableType (_ :: Proxy a)) =
  let fieldAlignment = alignment (undefined :: a)
      fieldSize = sizeOf (undefined :: a)
      start = alignUp offsetV fieldAlignment
      end = start + fieldSize
   in Field
        { startF = Offset start,
          alignmentF = Alignment fieldAlignment,
          sizeF = Size fieldSize,
          layoutF = PrimL fieldType
        }

data Layout
  = PrimL StorableType
  | StructL [Layout]
  | UnionL [Layout]

type ComputedLayoutBounds = (Container, [Field])

getContainerBounds :: ComputedLayoutBounds -> Field
getContainerBounds (b, _) = b

computeLayout :: Offset -> Layout -> ComputedLayoutBounds
computeLayout offset (PrimL storable) =
  let b = fieldBoundsFrom offset storable
   in (b, [])
computeLayout offset unionL@(UnionL layouts) =
  let layoutBounds = map (computeLayout offset) layouts
      unionAlign = maximum (map (getAlignment . getContainerBounds) layoutBounds)
      unionSize = maximum (map (getSize . getContainerBounds) layoutBounds)
      -- start = alignUp offset unionAlign // take a look please
      container =
        Field
          { startF = offset,
            sizeF = Size unionSize,
            alignmentF = Alignment unionAlign,
            layoutF = unionL
          }
   in (container, [])
computeLayout offset structL@(StructL fields) =
  let (structEnd, fieldBounds') = getStructFieldBounds offset fields []
      structAlign = maximum $ map getAlignment fieldBounds'
      structSize = Size $ alignUp (coerce structEnd) (coerce structAlign)
      structBound =
        Field
          { startF = offset,
            alignmentF = Alignment structAlign,
            sizeF = structSize,
            layoutF = structL
          }
   in (structBound, fieldBounds')

-- bounds are in reverse . fields are in order
getStructFieldBounds :: Offset -> [Layout] -> [Field] -> (Offset, [Field])
getStructFieldBounds end [] bounds = (end, reverse bounds)
getStructFieldBounds offset (field : fields) bounds =
  let (bound, _) = computeLayout offset field
      end = getEndNonAligned bound
   in getStructFieldBounds end fields (bound : bounds)

peekField :: (Storable b) => Ptr a -> Field -> IO b
peekField ptr bounds =
  peekByteOff ptr (getOffset bounds)

pokeField :: (Storable b) => Ptr a -> (Field, b) -> IO ()
pokeField ptr (bounds, value) =
  pokeByteOff ptr (getOffset bounds) value

(->>) :: (Storable b) => Ptr a -> Field -> IO b
(->>) = peekField

(<<-) :: (Storable b) => Ptr a -> (Field, b) -> IO ()
ptr <<- (field, value) = pokeField ptr (field, value)

infix 8 <<-

infixl 8 ->>

toMaybePtr :: Ptr a -> Maybe (Ptr a)
toMaybePtr p
  | p == nullPtr = Nothing
  | otherwise = Just p

fromMaybePtr :: Maybe (Ptr a) -> Ptr a
fromMaybePtr Nothing = nullPtr
fromMaybePtr (Just p) = p

{-# INLINE forCArray #-}
forCArray :: (Storable a) => Ptr a -> Int -> (a -> IO ()) -> IO ()
forCArray !ptr0 !len f = go 0
  where
    go !i
      | i >= len = pure ()
      | otherwise = do
          x <- peekElemOff ptr0 i
          f x
          go (i + 1)
