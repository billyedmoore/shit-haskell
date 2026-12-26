{-# LANGUAGE ViewPatterns #-}
-- Regression test for irrefutable ViewPatterns in `do`-notation binds
-- (dataframe-parquet `(toList -> auxs) <- m` in `Identity` without `MonadFail`).
module Main where

import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Data.List.NonEmpty (NonEmpty (..))

data Wrapper a = MkWrapper a

unwrap :: Wrapper a -> a
unwrap (MkWrapper x) = x

dup :: a -> (a, a)
dup x = (x, x)

testIdentityView :: NonEmpty Int -> [Int]
testIdentityView ne = runIdentity $ do
  (toList -> xs) <- pure ne
  (reverse -> ys) <- pure xs
  (dup -> (a, b)) <- pure ys
  (MkWrapper (id -> z)) <- pure (MkWrapper (sum a + sum b))
  pure (z : ys)

testNestedView :: Int -> (Int, Int)
testNestedView n = runIdentity $ do
  ((+ 1) -> (* 2) -> x) <- pure n
  (MkWrapper (unwrap -> y)) <- pure (MkWrapper (MkWrapper (x + 3)))
  pure (x, y)

main :: IO ()
main = do
  print (testIdentityView (1 :| [2, 3]))
  print (testNestedView 5)
