{-# LANGUAGE BangPatterns #-}

import Data.Int
import Foreign
import System.CPUTime
import Text.Printf
import qualified Vector as V

n :: Int
n = 100000000

time :: String -> IO a -> IO a
time label action = do
  start <- getCPUTime
  !result <- action
  end <- getCPUTime
  let diff = fromIntegral (end - start) / 1e12 :: Double
  printf "%s: %.3f sec\n" label diff
  return result

-- tight pointer loop like C
sumPtr :: Ptr Int32 -> Int -> IO Int64
sumPtr ptr n = go 0 0
  where
    go !i !acc
      | i == n = return acc
      | otherwise = do
          x <- peekElemOff ptr i
          go (i + 1) (acc + fromIntegral x)

main :: IO ()
main = do
  vec <- time "push" $ do
    v0 <- V.init :: IO (V.Vector Int32)
    pushLoop v0 0

  time "sum" $ do
    s <- sumPtr (V.unsafePtr vec) n
    print s

  V.freeVector vec

pushLoop :: V.Vector Int32 -> Int -> IO (V.Vector Int32)
pushLoop v i
  | i == n = return v
  | otherwise = do
      v' <- V.push v (fromIntegral i)
      pushLoop v' (i + 1)
