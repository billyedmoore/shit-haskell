{-# LANGUAGE NoViewPatterns #-}
module Main where
f :: Int -> Int
f (id -> x) = x
main :: IO ()
main = print (f 1)
