{-# LANGUAGE TypeApplications #-}
module Main where
f :: Int -> Int
f x = x + 1
bad :: Int
bad = f @Int 1
main :: IO ()
main = print bad
