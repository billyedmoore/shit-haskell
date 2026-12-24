{-# LANGUAGE LinearTypes #-}
module Main where

f :: Int -> a %1 -> (Int, a)
f n x = (n, x)

bad1 :: a %1 -> (Int, a)
bad1 y = f 0 $ y

main :: IO ()
main = print (bad1 (1 :: Int))
