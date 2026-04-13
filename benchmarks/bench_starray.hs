{-# LANGUAGE BangPatterns #-}

import Control.Monad
import Control.Monad.ST
import Data.Array.ST
import Data.Array.Unboxed
import Data.Int
import System.CPUTime
import Text.Printf

n :: Int
n = 100000000

time :: String -> IO a -> IO a
time label action = do
  start <- getCPUTime
  !result <- action
  end <- getCPUTime
  let diff = fromIntegral (end - start) / 1e12 :: Double
  printf "%s: %0.3f sec\n" label diff
  return result

sumUArray :: UArray Int Int32 -> Int64
sumUArray arr = go 0 0
  where
    (lo, hi) = bounds arr
    go !i !acc
      | i > hi = acc
      | otherwise = go (i + 1) (acc + fromIntegral (arr ! i))

main :: IO ()
main = do
  arr <- time "allocate+fill" $
    return $
      runSTUArray $ do
        arr <- newArray_ (0, n - 1) :: ST s (STUArray s Int Int32)
        forM_ [0 .. n - 1] $ \i ->
          writeArray arr i (fromIntegral i)
        return arr

  time "sum" $ do
    let !s = sumUArray arr
    print s
