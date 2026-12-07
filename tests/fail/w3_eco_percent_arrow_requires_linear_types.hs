module Main where

-- %1 -> requires LinearTypes (matches GHC 9.12.2).
f :: Int %1 -> Int
f x = x

main :: IO ()
main = print (f 1)
