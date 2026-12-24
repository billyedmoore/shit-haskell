{-# LANGUAGE LinearTypes #-}
module Main where

badDup :: Int -> (Int, Int)
badDup x = let %1 y = x; z = y in (y, z)

main :: IO ()
main = print (badDup 1)
