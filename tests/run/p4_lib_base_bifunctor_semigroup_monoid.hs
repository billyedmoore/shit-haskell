module Main where

import Data.Bifoldable
import Data.Bifunctor
import Data.Bitraversable
import qualified Data.List.NonEmpty as NE
import Data.Monoid (Alt(..), Ap(..), Dual(..), Endo(..), Sum(..))
import Data.Semigroup (Arg(..), Max(..), Min(..), stimes)

main :: IO ()
main = do
  let b1 = bimap (+ 1) (* 2) (3 :: Int, 4 :: Int)
      b2 = bifoldr (+) (+) 0 (Left 10 :: Either Int Int)
      b3 = bitraverse (\x -> Just (x + 1)) (\y -> Just (y * 3)) (Right 5 :: Either Int Int)
      ne = 3 NE.:| [1, 4, 1, 5 :: Int]
      sg = (stimes (3 :: Int) "ab", Min (5 :: Int) <> Min 2, Max (5 :: Int) <> Max 9, Arg (1 :: Int) "a" < Arg 2 "b")
      mn = (getDual (Dual "a" <> Dual "b"), appEndo (Endo (+ 1) <> Endo (* 2)) (5 :: Int), getAlt (Alt Nothing <> Alt (Just (7 :: Int))), getAp (Ap (Just (Sum (3 :: Int))) <> Ap (Just (Sum 4))))
  print (b1, b2, b3, NE.sort ne, sg, mn)
