{-# LANGUAGE PatternSynonyms #-}
module Main where

import Defs

rangeWidth :: Range -> Int
rangeWidth (Span lo hi) = hi - lo

main :: IO ()
main = do
  let r1 = mkRange 10 3
      r2 = Span 20 5
  print (r1, rangeWidth r1)
  print (r2, rangeWidth r2)
  let bInt = mkBucket ([1, 2, 3, 4] :: [Int]) :: Bucket Int
      bStr = mkBucket "haskell" :: Bucket String
  print (bInt, bucketSize bInt)
  print (bStr, bucketSize bStr)
