{-# LANGUAGE LinearTypes #-}
module Main where

f :: Bool -> Int %1 -> Int
f b x = case b of
  True  -> x
  False -> 0

main :: IO ()
main = print (f True 1)
