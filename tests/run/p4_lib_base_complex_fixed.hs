module Main where

import Data.Complex
import Data.Fixed

main :: IO ()
main = do
  let z1 = 3.0 :+ 4.0 :: Complex Double
      z2 = 1.0 :+ (-2.0) :: Complex Double
      p  = z1 * z2
      c  = conjugate z1
      mag = magnitude z1
      f1 = 12.345 :: Milli
      f2 = 3.5 :: Milli
      q  = div' f1 f2 :: Int
      r  = mod' f1 f2
  print (p, c, mag, showFixed False (12.300 :: Milli), showFixed True (12.300 :: Milli), q, r, (1.25 :: Centi) + 2.75)
