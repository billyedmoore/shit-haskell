module Main where
import Data.Bits
import Data.Word

main :: IO ()
main = do
  let ws64 = [0, 1, 0x8000000000000000, 0x0123456789abcdef, maxBound :: Word64]
      ws32 = [0, 1, 0x80000000, 0x12345678, maxBound :: Word32]
      ws16 = [0, 1, 0x8000, 0x1234, maxBound :: Word16]
      ws8  = [0, 1, 0x80, 0xa5, maxBound :: Word8]
  print (map popCount ws64, map countLeadingZeros ws64, map countTrailingZeros ws64)
  print (map byteSwap64 ws64, map bitReverse64 ws64)
  print (map byteSwap32 ws32, map bitReverse32 ws32)
  print (map byteSwap16 ws16, map bitReverse16 ws16)
  print (map bitReverse8 ws8, finiteBitSize (0 :: Word64))
