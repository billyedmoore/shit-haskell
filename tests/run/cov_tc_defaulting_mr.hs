{-# LANGUAGE NoMonomorphismRestriction #-}
module Main where

default (Double, Integer)

polyVal :: Num a => a
polyVal = 1 + 2 + 3

unannotatedPoly = 10 + 5

main :: IO ()
main = do
  -- Defaulted to Double via default (Double, Integer)
  print (1 + 2)
  print (show (10 - 3))
  -- Under NoMonomorphismRestriction, unannotatedPoly is usable at multiple Num types
  let a = unannotatedPoly :: Int
      b = unannotatedPoly :: Double
      c = unannotatedPoly :: Integer
  print (a, b, c)
  print (polyVal :: Int, polyVal :: Double)
