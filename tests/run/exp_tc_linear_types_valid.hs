{-# LANGUAGE GADTs, LinearTypes #-}
module Main where

data Ur a where
  Ur :: a -> Ur a

data LPair a b where
  LPair :: a %1 -> b %1 -> LPair a b

swapL :: LPair a b %1 -> LPair b a
swapL (LPair x y) = LPair y x

consumeL :: LPair (Ur Int) (Ur Int) %1 -> Int
consumeL (LPair (Ur a) (Ur b)) = a + b

main :: IO ()
main = print (consumeL (swapL (LPair (Ur 10) (Ur 32))))
