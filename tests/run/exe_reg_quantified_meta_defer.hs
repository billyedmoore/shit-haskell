{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
-- Regression test for dataframe-learn `EGraph.hs`:
-- A wanted quantified constraint (`forall a. Ord a => Ord (l0 a)`) whose head
-- still mentions an unsolved unification variable `l0` must defer to residual
-- instead of failing immediately inside a local binding before the outer call
-- site instantiates `l0`.
module Main where

newtype Box l = Box (l Int)

rebuild :: (forall a. Ord a => Ord (l a)) => Box l -> Box l -> Ordering
rebuild (Box x) (Box y) = compare x y

runBox :: Box Maybe -> Int -> Ordering
runBox b n = go n b
  where
    go k cur
      | k <= 0 = rebuild cur (Box (Just 10))
      | otherwise = go (k - 1) cur

main :: IO ()
main = do
  print (runBox (Box (Just 5)) 2)
  print (runBox (Box (Just 10)) 0)
  print (runBox (Box (Just 15)) 1)
