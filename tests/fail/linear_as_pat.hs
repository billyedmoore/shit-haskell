{-# LANGUAGE LinearTypes #-}
module Main where

badAs :: (a, b) %1 -> ((a, b), a)
badAs p@(x, _) = (p, x)

main :: IO ()
main = print (badAs (1 :: Int, True))
