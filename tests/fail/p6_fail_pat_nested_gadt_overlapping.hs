{-# LANGUAGE GADTs #-}
module Main where
data G a where
  GInt :: Int -> G Int
  GBool :: Bool -> G Bool
f :: G Int -> Int
f (GInt n) = n
f (GInt 0) = 99
main :: IO ()
main = print (f (GInt 1))
