{-# LANGUAGE NoMultiWayIf #-}
module Main where
x :: Int
x = if | True -> 1 | otherwise -> 2
main :: IO ()
main = print x
