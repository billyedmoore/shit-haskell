module Ops
  ( sumScores
  , scaleList
  ) where

import Orphan ()
import Types (Metric, Score (..))

{-# INLINABLE sumScores #-}
{-# SPECIALIZE sumScores :: [Metric] -> Int #-}
sumScores :: Score a => [a] -> Int
sumScores = go 0
  where
    go acc []       = acc
    go acc (x : xs) = let acc' = acc + score x in acc' `seq` go acc' xs

{-# NOINLINE [1] scaleList #-}
scaleList :: Int -> [Int] -> [Int]
scaleList k = map (* k)

{-# RULES
"scaleList/scaleList" forall a b xs. scaleList a (scaleList b xs) = scaleList (a * b) xs
#-}
