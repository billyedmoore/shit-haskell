{-# LANGUAGE GADTs #-}
module Main where
data G a where
  GInt :: Int -> G Int
  GBool :: Bool -> G Bool
f :: G Int -> Bool -> Int
f (GInt n) True = n
main :: IO ()
main = print (f (GInt 1) True)
