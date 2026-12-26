module Main where

import qualified Data.Map.Lazy as ML

main :: IO ()
main = do
  -- Lazy Map must NOT force unused values on insert/delete/alter
  let m0 = ML.fromList [(1 :: Int, 10 :: Int), (2, error "lazy-v2"), (3, 30)]
      m1 = ML.insert 4 (error "lazy-v4") m0
      m2 = ML.delete 2 (ML.delete 4 m1)
      m3 = ML.alter (maybe (Just 50) (Just . (+ 5))) 3 m2
      m4 = ML.unionWith (+) m3 (ML.fromList [(1, 1), (5, 55)])
      (lt, eq, gt) = ML.splitLookup 3 m4
      (acc, m5) = ML.mapAccum (\s v -> (s + v, v * 2)) 0 m4
  print (ML.toList m2, ML.toList m4, ML.toList lt, eq, ML.toList gt, acc, ML.toList m5)
