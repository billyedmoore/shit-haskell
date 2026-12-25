module Main where

import Control.Monad (forM_)
import Control.Monad.ST (ST)
import Data.Array.ST (STUArray, newArray, newListArray, readArray, runSTUArray, writeArray)
import Data.Array.Unboxed (UArray, (!))
import qualified Data.Array.Unboxed as U

insertionSort :: [Int] -> UArray Int Int
insertionSort xs = runSTUArray $ do
  let n = length xs
  arr <- newListArray (0, n - 1) xs :: ST s (STUArray s Int Int)
  forM_ [1 .. n - 1] $ \i -> do
    key <- readArray arr i
    let shift j
          | j < 0 = writeArray arr 0 key
          | otherwise = do
              v <- readArray arr j
              if v > key
                then do
                  writeArray arr (j + 1) v
                  shift (j - 1)
                else writeArray arr (j + 1) key
    shift (i - 1)
  pure arr

prefixSums :: UArray Int Int -> UArray Int Int
prefixSums src = runSTUArray $ do
  let (lo, hi) = U.bounds src
  out <- newArray (lo, hi) 0 :: ST s (STUArray s Int Int)
  let go i acc
        | i > hi = pure ()
        | otherwise = do
            let acc' = acc + src ! i
            writeArray out i acc'
            go (i + 1) acc'
  go lo 0
  pure out

main :: IO ()
main = do
  let sorted = insertionSort [7, 2, 9, 1, 5, 3, 8, 4, 6, 0]
      prefs  = prefixSums sorted
      rev    = U.ixmap (0, 9) (\i -> 9 - i) sorted
  print (U.elems sorted)
  print (U.elems prefs)
  print (U.elems rev)

  let hist = U.accumArray (+) (0 :: Int) (0, 4) [(x `mod` 5, 1) | x <- [1 .. 23 :: Int]] :: UArray Int Int
  print (U.assocs hist)

  let mat = U.array ((0, 0), (1, 2))
        [ ((0, 0), 1.5), ((0, 1), 2.0), ((0, 2), 3.5)
        , ((1, 0), 4.0), ((1, 1), 5.5), ((1, 2), 6.0)
        ] :: UArray (Int, Int) Double
      trans = U.ixmap ((0, 0), (2, 1)) (\(r, c) -> (c, r)) mat
  print (U.assocs trans)
