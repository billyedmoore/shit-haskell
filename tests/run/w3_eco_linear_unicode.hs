{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE RankNTypes #-}
module Main where

-- LinearTypes + UnicodeSyntax (without DataKinds):
-- ⊸ (U+22B8), %1 ->, %m ->, and higher-rank RHS after linear arrow.

data Box a = Box a deriving Show

wrap ∷ a ⊸ Box a
wrap x = Box x

pairLin ∷ a %1 -> b ⊸ (a, b)
pairLin x y = (x, y)

swapLin ∷ (a, b) ⊸ (b, a)
swapLin (x, y) = (y, x)

applyPoly ∷ ∀ m a b. (a %m -> b) -> a %m -> b
applyPoly f x = f x

higherRank ∷ Int ⊸ ∀ a. a %1 -> (Int, a)
higherRank n x = (n, x)

main ∷ IO ()
main = do
  print (wrap (41 :: Int))
  print (pairLin (10 :: Int) (32 :: Int))
  print (swapLin (1 :: Int, "two"))
  print (applyPoly wrap (99 :: Int))
  print (higherRank 7 "ok")
