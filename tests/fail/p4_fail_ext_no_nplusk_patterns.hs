{-# LANGUAGE GHC2021, NoNPlusKPatterns #-}
module Main where
f :: Int -> Int
f (n + 1) = n
f _ = 0
main :: IO ()
main = print (f 3)
