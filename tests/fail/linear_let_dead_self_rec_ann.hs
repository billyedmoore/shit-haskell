{-# LANGUAGE LinearTypes #-}
module Main where

f :: Int -> Int
f _ = let %1 y = let d = y in (1 :: Int) in y

main :: IO ()
main = print (f 1)
