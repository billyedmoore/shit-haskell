{-# LANGUAGE LinearTypes #-}
module Main where

f :: a %1 -> (a, a)
f x = (x, x)

main :: IO ()
main = print (f (1 :: Int))
