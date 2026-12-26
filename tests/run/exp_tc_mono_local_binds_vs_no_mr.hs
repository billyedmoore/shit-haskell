{-# LANGUAGE NoMonomorphismRestriction #-}
module Main where

polyZero :: Num a => a
polyZero = 0

polyVal = 1 + 2

main :: IO ()
main = do
  let i = polyVal :: Int
      d = polyVal :: Double
  print (i, d, polyZero :: Int, polyZero :: Double)
