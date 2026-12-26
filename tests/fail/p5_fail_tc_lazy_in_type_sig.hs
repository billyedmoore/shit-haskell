{-# LANGUAGE StrictData #-}
module Main where

f :: ~(Int, Int) -> Int
f ~(a, _) = a

main :: IO ()
main = print (f (1, 2))
