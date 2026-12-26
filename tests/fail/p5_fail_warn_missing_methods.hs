module Main (main) where

class TwoMethods a where
  m1 :: a -> Int
  m2 :: a -> Int

data T = T

instance TwoMethods T where
  m1 T = 1

main :: IO ()
main = print (m1 T)
