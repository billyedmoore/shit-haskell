module Main where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS

main :: IO ()
main = do
  let im = IM.fromList [(-100, "neg"), (0, "zero"), (minBound, "min"), (maxBound, "max"), (42, "mid")]
      (old, im2) = IM.updateLookupWithKey (\k v -> Just (v ++ show k)) 42 im
      (lo, hi) = IM.split 0 im2
      s1 = IS.fromList [-50, -1, 0, 1, 50, minBound, maxBound]
      s2 = IS.fromList [-1, 0, 2, 50]
  print (old, IM.keys lo, IM.keys hi, IS.toList (IS.intersection s1 s2), IS.toList (IS.difference s1 s2), IS.findMin s1, IS.findMax s1)
