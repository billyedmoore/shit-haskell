module Main where
import Data.Bits
import Data.Int
import Data.Word

main :: IO ()
main = do
  let i8  = (127 :: Int8) + 1
      i16 = (-32768 :: Int16) - 1
      i32 = (2147483647 :: Int32) + 1
      i64 = (maxBound :: Int64) + 1
      w8  = (255 :: Word8) + 2
      w16 = byteSwap16 (0x1234 :: Word16)
      w32 = byteSwap32 (0x12345678 :: Word32)
      w64 = byteSwap64 (0x0102030405060708 :: Word64)
  print (i8, i16, i32, i64 == minBound)
  print (w8, w16, w32, w64)
  print (popCount (0xF0F0 :: Word32), countLeadingZeros (0x00FF0000 :: Word32), countTrailingZeros (0x00FF0000 :: Word32))
  print (rotateL (0x80000001 :: Word32) 1, rotateR (0x80000001 :: Word32) 1)
  print (shiftR (-16 :: Int32) 2, shiftR (0xFFFFFFF0 :: Word32) 2)
