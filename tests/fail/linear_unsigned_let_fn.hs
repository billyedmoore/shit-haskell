{-# LANGUAGE LinearTypes #-}
module Main where

badLocal :: a %1 -> a
badLocal x = let g y = y in g x

main :: IO ()
main = print (badLocal (1 :: Int))
