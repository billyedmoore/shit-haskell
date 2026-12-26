{-# LANGUAGE GADTs #-}
module Main where

data G a where
  GInt :: Int -> G Int

f (GInt n) = n + 1

main :: IO ()
main = print (f (GInt 1))
