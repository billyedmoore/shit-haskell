{-# LANGUAGE LinearTypes #-}
module Main where

badScope :: Int -> Int
badScope x = let %m y = x in y

main :: IO ()
main = print (badScope 1)
