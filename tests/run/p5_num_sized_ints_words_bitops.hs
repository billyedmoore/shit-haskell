module Main (main) where

import Control.Exception (ArithException(..), evaluate, try)
import Data.Bits
import Data.Int
import Data.Word

checkOverflow :: IO a -> IO String
checkOverflow act = do
  r <- try act
  pure $ case r of
    Left Overflow -> "Overflow"
    Left e        -> show e
    Right _       -> "NoError"

main :: IO ()
main = do
  -- Wraparound & minBound negation
  print ((maxBound :: Int8) + 1 == minBound, negate (minBound :: Int8) == minBound)
  print ((maxBound :: Int16) + 1 == minBound, negate (minBound :: Int16) == minBound)
  print ((maxBound :: Int32) + 1 == minBound, negate (minBound :: Int32) == minBound)
  print ((maxBound :: Int64) + 1 == minBound, negate (minBound :: Int64) == minBound)
  print ((maxBound :: Word8) + 1 == 0, (0 :: Word8) - 1 == maxBound)
  print ((maxBound :: Word16) + 1 == 0, (0 :: Word16) - 1 == maxBound)
  print ((maxBound :: Word32) + 1 == 0, (0 :: Word32) - 1 == maxBound)
  print ((maxBound :: Word64) + 1 == 0, (0 :: Word64) - 1 == maxBound)

  -- minBound `quot`/`div` (-1) raises Overflow
  print =<< checkOverflow (evaluate ((minBound :: Int8) `quot` (-1)))
  print =<< checkOverflow (evaluate ((minBound :: Int16) `div` (-1)))
  print =<< checkOverflow (evaluate ((minBound :: Int32) `quot` (-1)))
  print =<< checkOverflow (evaluate ((minBound :: Int64) `div` (-1)))

  -- Bitops: popCount, countLeadingZeros, countTrailingZeros, rotate, shift >= width
  let w8  = 0xA5 :: Word8
      w16 = 0x1234 :: Word16
      w32 = 0x12345678 :: Word32
      w64 = 0x0123456789ABCDEF :: Word64
  print (popCount w8, countLeadingZeros w8, countTrailingZeros w8, countLeadingZeros (0 :: Word8), countTrailingZeros (0 :: Word8))
  print (popCount w16, countLeadingZeros w16, countTrailingZeros w16, byteSwap16 w16, bitReverse16 w16)
  print (popCount w32, countLeadingZeros w32, countTrailingZeros w32, byteSwap32 w32, bitReverse32 w32)
  print (popCount w64, countLeadingZeros w64, countTrailingZeros w64, byteSwap64 w64, bitReverse64 w64)
  print (bitReverse8 w8)
  print (rotateL w8 3, rotateR w8 3, rotateL w32 13, rotateR w32 13, rotateL w64 17, rotateR w64 17)
  print (shiftL w8 8, shiftR w8 8, shiftL (0xFF :: Word32) 32, shiftR (-1 :: Int32) 31, shiftR (-1 :: Int32) 32)

  -- Sign-extension vs zero-extension
  let s8 :: Int8
      s8 = -5
      u8 :: Word8
      u8 = 251
  print (fromIntegral s8 :: Int64, fromIntegral s8 :: Word64)
  print (fromIntegral u8 :: Int64, fromIntegral u8 :: Word64)
