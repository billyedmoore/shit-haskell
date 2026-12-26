{-# LANGUAGE LinearTypes #-}
module Main where

-- Illegal: linear parameter is consumed twice.
dup :: a %1 -> (a, a)
dup x = (x, x)

main :: IO ()
main = print (dup (1 :: Int))
