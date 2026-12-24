{-# LANGUAGE LinearTypes #-}
module Main where

f :: (Int, Int)
f = let %1 y = (1 :: Int) in (y, y)

main :: IO ()
main = print f
