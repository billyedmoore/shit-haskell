{-# LANGUAGE LinearTypes #-}
module Main where

badMut :: Int %1 -> [Int]
badMut x = let %1 a = x : b; b = a in a

main :: IO ()
main = print (take 1 (badMut 1))
