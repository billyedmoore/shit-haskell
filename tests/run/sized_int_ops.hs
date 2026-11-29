-- Sized Int/Word comparisons, conversions and wrapping arithmetic (compiled as the base
-- operations where they are equal: a sized value is held extended to the full width).
import Data.Int
import Data.Word

bytes :: [Word8]
bytes = [0, 1, 0x1f, 0x20, 0x22, 0x5c, 0x7f, 0x80, 0xfe, 0xff]

classify :: Word8 -> Char
classify w
  | w == 0x5c = 'b'
  | w == 0x22 = 'q'
  | w >= 0x20 && w < 0x80 = 'p'
  | w > 0x7f = 'h'
  | otherwise = 'c'
{-# NOINLINE classify #-}

main :: IO ()
main = do
  putStrLn (map classify bytes)
  print [fromIntegral w :: Int | w <- bytes, w /= 0]
  print (map (+ 200) bytes, map (* 3) bytes)
  print [(a < b, a <= b, a > b, a >= b) | a <- [-128, -1, 0, 127 :: Int8], b <- [-1, 0 :: Int8]]
  print (map (fromIntegral :: Int -> Int8) [127, 128, 255, -129], map (fromIntegral :: Int -> Word16) [65535, 65536, -1])
  print (sum (map fromIntegral (concat (replicate 1000 bytes))) :: Int, maximum [x * 7 | x <- [1 .. 100 :: Int16]])
  print [(x `quotRem` 7, x `divMod` (-3)) | x <- [-100, -1, 99 :: Int32]]
