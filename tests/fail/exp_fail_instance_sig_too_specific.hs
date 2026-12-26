{-# LANGUAGE InstanceSigs #-}
module Main where
class Poly a where
  pick :: a -> b -> b
instance Poly Int where
  pick :: Int -> Int -> Int
  pick _ x = x
main :: IO ()
main = pure ()
