{-# LANGUAGE OrPatterns #-}
module Main where

f :: Either Int Int -> Int
f (Left x; Right _) = x

main :: IO ()
main = print (f (Left 1))
