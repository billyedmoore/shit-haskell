{-# LANGUAGE Haskell2010, PatternSignatures #-}
module Main where

addOne :: Int -> Int
addOne (x :: Int) = x + 1

main :: IO ()
main = print (addOne 41)
