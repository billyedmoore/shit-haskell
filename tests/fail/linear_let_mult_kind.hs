{-# LANGUAGE LinearTypes #-}
module Main where

badKind :: Int -> Int
badKind x = let %Int y = x in y

main :: IO ()
main = print (badKind 1)
