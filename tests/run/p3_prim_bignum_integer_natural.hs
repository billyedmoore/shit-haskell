module Main where

import Data.Bits
import Data.Int (Int64)
import Data.Word (Word64)
import Numeric.Natural (Natural, minusNaturalMaybe)

-- Covers ghc-bignum / Integer / Natural multi-limb arithmetic, negative
-- quotRem vs divMod, gcd/lcm, cross-limb shifts, bitwise ops, and conversions.

main :: IO ()
main = do
  let a = (2 :: Integer) ^ (200 :: Int) + 12345678901234567890123456789
      b = (3 :: Integer) ^ (120 :: Int) + 9876543210987654321
      negA = negate a
  print (a + b)
  print (a - b)
  print (a * b)
  print (quotRem a b)
  print (quotRem negA b)
  print (divMod negA b)
  print (gcd (a * 7919) (b * 7919))
  print (lcm (12345678901234567890 :: Integer) 98765432109876543210)
  -- Cross-limb shifts & bitwise ops
  let shL = shiftL a 73
      shR = shiftR shL 73
  print (shR == a)
  print (shiftR (negate ((1 :: Integer) `shiftL` 130) - 1) 65)
  print (a .&. b)
  print (a .|. b)
  print (xor a b)
  print (complement a + a)
  print (testBit a 200, testBit a 199, popCount ((1 :: Integer) `shiftL` 150 - 1))
  -- Natural operations & underflow check
  let n1 = fromInteger a :: Natural
      n2 = fromInteger b :: Natural
  print (minusNaturalMaybe n1 n2)
  print (minusNaturalMaybe n2 n1)
  print (quotRem n1 n2)
  print (fromInteger (2 ^ (63 :: Int) - 1) :: Int64)
  print (fromInteger (2 ^ (64 :: Int) - 1) :: Word64)
  print (round (fromInteger ((1 :: Integer) `shiftL` 100) :: Double) :: Integer)
