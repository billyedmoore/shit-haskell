{-# LANGUAGE ViewPatterns #-}
module Main where
f :: Int -> Int
f ((> 0) -> True) = 1
main :: IO ()
main = print (f 1)
