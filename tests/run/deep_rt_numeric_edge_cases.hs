module Main where

import Data.Bits (clearBit, popCount, setBit, shiftL, shiftR, testBit)
import Data.Ratio (Rational, (%), approxRational)
import Numeric.Natural (Natural, minusNaturalMaybe)

main :: IO ()
main = do
  -- Int minBound edge cases (two's complement)
  let lo = minBound :: Int
      hi = maxBound :: Int
  print (negate lo == lo, abs lo == lo, hi + 1 == lo, lo - 1 == hi)
  print (lo `quotRem` 7, lo `divMod` 7)
  print (lo `quotRem` (-7), lo `divMod` (-7))

  -- Word wraparound underflow/overflow
  let w0 = 0 :: Word
      wMax = maxBound :: Word
  print (w0 - 1 == wMax, wMax + 1 == 0, wMax - 5 == (w0 - 6))

  -- 512-bit Integer arithmetic and bit manipulation
  let bigA = (1 :: Integer) `shiftL` 500 + 0x123456789ABCDEF
      bigB = (1 :: Integer) `shiftL` 499 + 987654321
      bigProd = bigA * bigB
      (q, r) = bigProd `quotRem` bigA
  print (q == bigB, r == 0)
  print (testBit bigA 500, testBit bigA 499, testBit (setBit bigA 499) 499, testBit (clearBit bigA 500) 500)
  print ((bigA `shiftR` 496) == 16, popCount (setBit (0 :: Integer) 128 + setBit 0 7 + 1))

  -- Natural subtraction via minusNaturalMaybe
  let n1 = 100000000000000000000 :: Natural
      n2 = 99999999999999999958 :: Natural
  print (minusNaturalMaybe n1 n2, minusNaturalMaybe n2 n1, minusNaturalMaybe n1 n1)

  -- Rational operations
  let r1 = 22 % 7 :: Rational
      r2 = (-7) % 2 :: Rational
      r3 = 5 % 2 :: Rational
  print (approxRational (3.14159265 :: Double) 0.001)
  print (properFraction r1 :: (Int, Rational), properFraction r2 :: (Int, Rational))
  print (truncate r2 :: Int, floor r2 :: Int, ceiling r2 :: Int, round r2 :: Int)
  print (round r3 :: Int, round ((7 % 2) :: Rational) :: Int)
