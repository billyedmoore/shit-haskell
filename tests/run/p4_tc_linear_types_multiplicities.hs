{-# LANGUAGE LinearTypes, GADTs, DataKinds, PolyKinds #-}
module Main where

import GHC.Types (Multiplicity(..))

data Ur a where
  Ur :: a -> Ur a

swapLin :: (a, b) %1 -> (b, a)
swapLin (x, y) = (y, x)

polyId :: forall (m :: Multiplicity) a. a %m -> a
polyId x = x

consumeUr :: Ur Int %1 -> Int
consumeUr (Ur n) = n + n

main :: IO ()
main = do
  print (swapLin (1 :: Int, "two"))
  print (polyId (42 :: Int))
  print (consumeUr (Ur 21))
