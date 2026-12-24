{-# LANGUAGE LinearTypes #-}
module Main where

swapLazy :: (a, b) %1 -> (b, a)
swapLazy p = let (x, y) = p in (y, x)

main :: IO ()
main = print (swapLazy (1 :: Int, 2 :: Int))
