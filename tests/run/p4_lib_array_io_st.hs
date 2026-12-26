module Main where

import Control.Monad (forM_)
import Data.Array.IO
import Data.Array.ST
import Data.Array.Unboxed

sieve :: Int -> UArray Int Bool
sieve n = runSTUArray $ do
  a <- newArray (2, n) True
  forM_ [2..n] $ \i -> do
    p <- readArray a i
    if p
      then forM_ [i*i, i*i+i .. n] $ \j -> writeArray a j False
      else pure ()
  pure a

main :: IO ()
main = do
  ioa <- newArray (0, 4) (0 :: Int) :: IO (IOArray Int Int)
  forM_ [0..4] $ \i -> writeArray ioa i (i * i + 1)
  es <- getElems ioa
  iou <- newArray (0, 3) (10 :: Int) :: IO (IOUArray Int Int)
  writeArray iou 2 99
  u2 <- readArray iou 2
  let primes = [i | (i, True) <- assocs (sieve 30)]
  print (es, u2, primes)
