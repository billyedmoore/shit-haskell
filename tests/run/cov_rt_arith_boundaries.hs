module Main where

import Control.Exception (ArithException(..), evaluate, try)
import Data.Bits
import Data.Int
import Data.Word
import Numeric.Natural

main :: IO ()
main = do
  -- Signed minBound/maxBound wraparound across Int8/16/32/64/Int
  print (maxBound + 1 == (minBound :: Int8), minBound - 1 == (maxBound :: Int8), negate (minBound :: Int8) == minBound)
  print (maxBound + 1 == (minBound :: Int16), negate (minBound :: Int16) == minBound)
  print (maxBound + 1 == (minBound :: Int32), negate (minBound :: Int32) == minBound)
  print (maxBound + 1 == (minBound :: Int64), negate (minBound :: Int64) == minBound)
  print (maxBound + 1 == (minBound :: Int), negate (minBound :: Int) == minBound)
  -- Unsigned wraparound
  print (maxBound + 1 == (0 :: Word8), (0 :: Word8) - 1 == maxBound)
  print (maxBound + 1 == (0 :: Word16), (0 :: Word16) - 1 == maxBound)
  print (maxBound + 1 == (0 :: Word32), (0 :: Word32) - 1 == maxBound)
  print (maxBound + 1 == (0 :: Word64), (0 :: Word64) - 1 == maxBound)
  -- quotRem vs divMod for all 4 sign combinations
  let pairs = [(17, 5), (17, -5), (-17, 5), (-17, -5), (-15, 5), (15, -5)] :: [(Int, Int)]
  print [quotRem a b | (a, b) <- pairs]
  print [divMod a b  | (a, b) <- pairs]
  -- Data.Bits operations
  let w = 0x123456789ABCDEF0 :: Word64
  print (popCount w, countLeadingZeros w, countTrailingZeros w)
  print (rotateL w 12, rotateR w 12, unsafeShiftR w 16, shiftL (1 :: Word64) 63)
  print (testBit w 4, testBit w 3, setBit (0 :: Word8) 7, clearBit (255 :: Word8) 0, complementBit (0 :: Word8) 3)
  -- Large Integer (> 256-bit) arithmetic + Natural underflow
  let big1 = (10 :: Integer) ^ (80 :: Int) + 12345678901234567890123456789
      big2 = (10 :: Integer) ^ (40 :: Int) + 9876543210987654321
  let (q, r) = big1 `quotRem` big2
  print (q * big2 + r == big1, big1 `divMod` (-big2) == ((-q - 1), r - big2))
  let n1 = 1000000000000000000000000 :: Natural
      n2 = 777777777777777777 :: Natural
  print (n1 `quotRem` n2, n1 + n2 > n1)
  under <- try (evaluate ((5 :: Natural) - 10)) :: IO (Either ArithException Natural)
  print under
