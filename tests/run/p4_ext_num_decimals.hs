{-# LANGUAGE NumDecimals #-}
module Main where

main :: IO ()
main = do
  let a = 1.5e3 :: Int
      b = 2.25e4 :: Integer
      c = 1e6 :: Int
  print (a, b, c)
