{-# LANGUAGE Safe #-}
module Main where

safeSum :: [Int] -> Int
safeSum = foldr (+) 0

main :: IO ()
main = print (safeSum [1..10])
