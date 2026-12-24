{-# LANGUAGE LinearTypes #-}
module Main where

h :: Int -> a %1 -> Int -> (Int, a, Int)
h a b c = (a, b, c)

bad2 :: a %1 -> (Int, a, Int)
bad2 x = h 0 x $ 1

main :: IO ()
main = print (bad2 (2 :: Int))
