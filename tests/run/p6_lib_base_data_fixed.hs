module Main where
import Data.Fixed

main :: IO ()
main = do
  let a = 12.34 :: Centi
      b = -5.67 :: Centi
      m = 1.234567 :: Micro
      p = 0.000000000001 :: Pico
  print (a + b, a - b, a * b, a / 2)
  print (div' a (3 :: Centi) :: Int, mod' a (3 :: Centi))
  print (divMod' (-7.5 :: Deci) (2.0 :: Deci) :: (Int, Deci))
  print (showFixed True (1.50 :: Centi), showFixed False (1.50 :: Centi))
  print (resolution a, resolution m, resolution p)
  print (m + 0.000001, p * 1000)
