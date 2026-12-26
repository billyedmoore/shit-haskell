{-# LANGUAGE BangPatterns #-}
module Main where

f :: !Int -> Int
f x = x + 1

main :: IO ()
main = print (f 1)
