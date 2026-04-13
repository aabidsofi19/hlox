{-# LANGUAGE DeriveGeneric #-}

module Value where

import Foreign
import GHC.Generics

data Value = DoubleV Double | StringV String | BoolV Bool | NilV
  deriving (Show, Generic, Eq)

isTruthy :: Value -> Bool
isTruthy NilV = False
isTruthy (BoolV b) = b
isTruthy _ = True

instance Storable Value where
  sizeOf _ = sizeOf (undefined :: Double)
  alignment _ = alignment (undefined :: Double)

  peek ptr = do
    d <- peek (castPtr ptr)
    pure (DoubleV d)

  poke ptr (DoubleV d) =
    poke (castPtr ptr) d
