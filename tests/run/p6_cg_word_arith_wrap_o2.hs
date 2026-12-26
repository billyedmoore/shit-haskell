module Main where
import Data.Word

main :: IO ()
main = do
  let mw = maxBound :: Word
      mw8 = maxBound :: Word8
      mw16 = maxBound :: Word16
      mw32 = maxBound :: Word32
      mw64 = maxBound :: Word64
  print (mw + 1, (0 :: Word) - 1, mw `quot` 2, mw `rem` 3)
  print (mw > 0, (0 :: Word) < mw, compare mw 1)
  print (mw8 + 1, mw16 + 1, mw32 + 1, mw64 + 1)
  print ((0 :: Word8) - 1, (0 :: Word16) - 1, (0 :: Word32) - 1, (0 :: Word64) - 1)
  print (mw64 `quot` 17, mw64 `rem` 17)
