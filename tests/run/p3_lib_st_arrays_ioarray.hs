{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Control.Monad (forM_)
import Control.Monad.ST
import Data.Array.IArray
import Data.Array.IO
import Data.Array.ST
import Data.Array.Unboxed (UArray)
import Data.STRef

-- Covers Control.Monad.ST (STRef), Data.Array (accumArray/ixmap),
-- Data.Array.Unboxed (UArray), Data.Array.ST (STArray/STUArray/freeze/thaw),
-- and Data.Array.IO (IOArray/IOUArray).

stComputation :: (Int, [Int], [Int])
stComputation = runST go
  where
    go :: forall s. ST s (Int, [Int], [Int])
    go = do
      ref <- newSTRef (0 :: Int)
      arr <- newArray (0, 4) (0 :: Int) :: ST s (STArray s Int Int)
      uarr <- newArray (0, 4) (1 :: Int) :: ST s (STUArray s Int Int)
      forM_ [0..4] $ \i -> do
        modifySTRef' ref (+ (i * i))
        writeArray arr i (i * 10)
        v <- readArray uarr i
        writeArray uarr i (v + i * 3)
      s <- readSTRef ref
      fa <- freeze arr :: ST s (Array Int Int)
      fu <- freeze uarr :: ST s (UArray Int Int)
      pure (s, elems fa, elems fu)

main :: IO ()
main = do
  -- 1. Pure Array & UArray (accumArray, ixmap)
  let hist = accumArray (+) (0 :: Int) (0, 3) [(0,1),(2,5),(0,3),(3,7),(2,2)] :: Array Int Int
      rev  = ixmap (0, 3) (3 -) hist :: Array Int Int
      ua   = listArray (0, 4) [1.5, 2.5, 3.5, 4.5, 5.5] :: UArray Int Double
  print (assocs hist, elems rev, elems ua)

  -- 2. STRef + STArray + STUArray
  print stComputation

  -- 3. IOArray + IOUArray
  ioa <- newArray (1, 4) "x" :: IO (IOArray Int String)
  writeArray ioa 2 "two"
  writeArray ioa 4 "four"
  print =<< getBounds ioa
  print =<< getElems ioa

  iou <- newListArray (0, 3) [10, 20, 30, 40] :: IO (IOUArray Int Int)
  forM_ [0..3] $ \i -> do
    v <- readArray iou i
    writeArray iou i (v + i)
  print =<< getElems iou
