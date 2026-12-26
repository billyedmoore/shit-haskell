module Main where
import Data.Bits
import Data.Int
import Data.Word

main :: IO ()
main = do
  let x = 0x0f0f :: Word16
      y = 0x00ff :: Word16
  print (x .&. y, x .|. y, x `xor` y, complement x)
  print (bit 5 :: Word16, setBit x 4, clearBit x 0, complementBit x 1)
  print (testBit x 0, testBit x 4, popCount x, zeroBits :: Word16)
  print (bitSizeMaybe x, isSigned x, isSigned (0 :: Int16))
  print (toIntegralSized (200 :: Int) :: Maybe Word8, toIntegralSized (300 :: Int) :: Maybe Word8)
  print (toIntegralSized (-1 :: Int) :: Maybe Word8, toIntegralSized (-128 :: Int) :: Maybe Int8)
  let big = (1 :: Integer) `shiftL` 100 .|. 0x55
  print (testBit big 100, testBit big 99, popCount big, big `shiftR` 98)
