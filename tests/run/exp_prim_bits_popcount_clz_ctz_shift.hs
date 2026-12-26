module Main where
import Data.Bits
import Data.Word (Word16, Word32, Word64, Word8, bitReverse8, bitReverse32, bitReverse64, byteSwap32, byteSwap64)

main :: IO ()
main = do
  let w8  = 0xB4 :: Word8
      w16 = 0x0F30 :: Word16
      w32 = 0x12345678 :: Word32
      w64 = 0x0123456789ABCDEF :: Word64
  print (popCount w8, countLeadingZeros w8, countTrailingZeros w8)
  print (popCount w16, countLeadingZeros w16, countTrailingZeros w16)
  print (popCount w32, countLeadingZeros w32, countTrailingZeros w32)
  print (popCount w64, countLeadingZeros w64, countTrailingZeros w64)
  print (countLeadingZeros (0 :: Word32), countTrailingZeros (0 :: Word32))
  print (rotateL w32 8, rotateR w32 8, shiftL w32 4, shiftR w32 4)
  print (byteSwap32 w32, byteSwap64 w64)
  print (bitReverse8 w8, bitReverse32 w32, bitReverse64 w64)
  print (popCount ((-1) :: Int), testBit (0x80 :: Word8) 7, clearBit (0x80 :: Word8) 7)
