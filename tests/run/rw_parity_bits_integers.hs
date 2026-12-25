module Main where

import Data.Bits
import Data.Int
import Data.Word
import Numeric.Natural (Natural)

main :: IO ()
main = do
  -- Large Integer (> 128 bits) bit ops and division
  let a = (1 `shiftL` 200) - 1 :: Integer
      b = (1 `shiftL` 150) + 0x123456789ABCDEF :: Integer
      neg = negate (b `shiftL` 10)
  print (popCount a, popCount b, testBit a 199, testBit a 200)
  print (a .&. b == b, (a `xor` b) + b == a)
  print (clearBit (setBit (0 :: Integer) 130) 130 == 0)
  print (a `shiftR` 190, (b `shiftL` 5) `shiftR` 5 == b)
  print (neg `quotRem` 997, neg `divMod` 997)
  print (gcd (a - 1) (b * 6), lcm (12345678901234567890 :: Integer) 98765432109876543210)
  print (complement (0 :: Integer), complement (-1 :: Integer))

  -- Numeric.Natural
  let n1 = (1 `shiftL` 140) + 42 :: Natural
      n2 = (1 `shiftL` 70) + 7 :: Natural
  print (popCount n1, n1 `quotRem` n2)
  print ((n1 `xor` n2) `xor` n2 == n1)
  print ((n2 `shiftL` 65) `shiftR` 65 == n2)

  -- Fixed-width Int8..Int64 and Word8..Word64 wraparound, bounds, rotations, byteSwap
  print (minBound :: Int8, maxBound :: Int8, (maxBound :: Int8) + 1 == minBound, (minBound :: Int8) - 1 == maxBound)
  print (minBound :: Int16, maxBound :: Int16, (maxBound :: Int16) + 1 == minBound)
  print (minBound :: Int32, maxBound :: Int32, (maxBound :: Int32) + 1 == minBound)
  print (minBound :: Int64, maxBound :: Int64, (maxBound :: Int64) + 1 == minBound)
  print (maxBound :: Word8, (maxBound :: Word8) + 1, (0 :: Word8) - 1)
  print (maxBound :: Word16, (maxBound :: Word16) + 1, (0 :: Word16) - 1)
  print (maxBound :: Word32, (maxBound :: Word32) + 1, (0 :: Word32) - 1)
  print (maxBound :: Word64, (maxBound :: Word64) + 1, (0 :: Word64) - 1)

  print (rotateL (0x81 :: Word8) 1, rotateR (0x81 :: Word8) 1)
  print (countLeadingZeros (0x0010 :: Word16), countTrailingZeros (0x0010 :: Word16))
  print (countLeadingZeros (0 :: Word32), countTrailingZeros (0 :: Word32))
  print (byteSwap16 0x1234, byteSwap32 0x12345678, byteSwap64 0x0102030405060708)
  print (bitSizeMaybe (0 :: Int8), bitSizeMaybe (0 :: Word64), bitSizeMaybe (0 :: Integer))
