{-# LANGUAGE LinearTypes #-}
module Main where

badRec :: Int -> [Int]
badRec x = let %1 xs = x : xs in xs

main :: IO ()
main = print (take 1 (badRec 1))
