module Main where

import Data.Function (fix)

-- Covers explicit -O0 laziness, knot-tying, irrefutable patterns, infinite
-- streams, CAF sharing, and lazy case evaluation order.

fibs :: [Integer]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

repMin :: Tree Int -> Tree Int
repMin t =
  let (t', m) = go t m
  in t'
  where
    go (Leaf x) globalMin = (Leaf globalMin, x)
    go (Node l r) globalMin =
      let ~(l', ml) = go l globalMin
          ~(r', mr) = go r globalMin
      in (Node l' r', min ml mr)

data Tree a = Leaf a | Node (Tree a) (Tree a)
  deriving (Eq, Show)

lazyPair :: (Int, Int) -> Int
lazyPair ~(x, _) = x + 1

factFix :: Integer -> Integer
factFix = fix (\rec n -> if n <= 1 then 1 else n * rec (n - 1))

main :: IO ()
main = do
  print (take 12 fibs)
  print (repMin (Node (Node (Leaf 7) (Leaf 3)) (Leaf 9)))
  print (lazyPair (41, error "irrefutable rhs"))
  print (factFix 10)
  let xs = [1..] :: [Int]
  print (xs !! 100)
