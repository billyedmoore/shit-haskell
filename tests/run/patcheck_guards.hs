{-# LANGUAGE MultiWayIf #-}
module Main where

onlyGuarded :: Int -> Int
onlyGuarded x
  | x > 0 = x

guardedThenFallback :: Int -> Int
guardedThenFallback x
  | x > 0 = x
guardedThenFallback _ = 0

afterOtherwise :: Int -> Int
afterOtherwise x
  | x > 0 = 1
  | otherwise = 0
afterOtherwise _ = 2

multiIfIncomplete :: Int -> Int
multiIfIncomplete x = if
  | x > 0 -> 1

multiIfRedundant :: Int -> Int
multiIfRedundant x = if
  | x > 0 -> 1
  | True -> 2
  | otherwise -> 3

main :: IO ()
main = print (onlyGuarded 3, guardedThenFallback (-1), afterOtherwise 0, multiIfIncomplete 2, multiIfRedundant 0)
