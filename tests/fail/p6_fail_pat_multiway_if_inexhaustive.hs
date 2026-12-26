{-# LANGUAGE MultiWayIf #-}
module Main where
f :: Int -> Int
f x = if | x > 0 -> 1
main :: IO ()
main = print (f 1)
