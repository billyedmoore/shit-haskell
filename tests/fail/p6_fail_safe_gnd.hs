{-# LANGUAGE Safe, GeneralizedNewtypeDeriving #-}
module Main where
class C a where mc :: a -> Int
instance C Int where mc x = x
newtype N = N Int deriving C
main :: IO ()
main = print (mc (N 1))
