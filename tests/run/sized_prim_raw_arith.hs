{-# LANGUAGE BangPatterns #-}
-- Sized Int8..32 / Word8..32 arithmetic in strict loops (raw, unboxed registers) and boxed
-- positions: every result must wrap to its width exactly as GHC does.
import Data.Bits
import Data.Int
import Data.Word

loopW8 :: Int -> Word8 -> Word8
loopW8 0 !acc = acc
loopW8 n !acc = loopW8 (n - 1) ((acc * 7 + 13) `xor` (acc `shiftR` 3) + fromIntegral n)

loopI8 :: Int -> Int8 -> Int8
loopI8 0 !acc = acc
loopI8 n !acc = loopI8 (n - 1) (negate (acc * 5 - 3) + (acc `shiftL` 2) - fromIntegral n)

loopW16 :: Int -> Word16 -> Word16
loopW16 0 !acc = acc
loopW16 n !acc = loopW16 (n - 1) (acc * 31 + complement acc `quot` 7 + acc `rem` 10)

loopI16 :: Int -> Int16 -> Int16
loopI16 0 !acc = acc
loopI16 n !acc = loopI16 (n - 1) (acc * 257 - acc `quot` 3 + acc `rem` 5 + (acc `shiftR` 1))

loopW32 :: Int -> Word32 -> Word32
loopW32 0 !acc = acc
loopW32 n !acc = loopW32 (n - 1) (acc * 2654435761 + (acc .&. 0xff00ff) .|. (acc `shiftL` 5))

loopI32 :: Int -> Int32 -> Int32
loopI32 0 !acc = acc
loopI32 n !acc = loopI32 (n - 1) (acc * 1103515245 + 12345 - acc `quot` 9 + acc `rem` (-7))

-- Division by a runtime divisor (including -1 at minBound, and the narrowing of its result).
divs :: Int8 -> Int8 -> (Int8, Int8)
divs a b = (a `quot` b, a `rem` b)
{-# NOINLINE divs #-}

divsW :: Word16 -> Word16 -> (Word16, Word16)
divsW a b = (a `quot` b, a `rem` b)
{-# NOINLINE divsW #-}

hashBytes :: [Word8] -> Word32
hashBytes = go 2166136261
  where
    go !h [] = h
    go !h (b : bs) = go ((h `xor` fromIntegral b) * 16777619) bs

cmpCount :: Int -> Int
cmpCount m = length [() | i <- [0 .. m], let w = fromIntegral i :: Word8, let s = fromIntegral i :: Int8, w > 200 || s < -100]

main :: IO ()
main = do
  print (loopW8 100000 1, loopI8 100000 1, loopW16 100000 1)
  print (loopI16 100000 1, loopW32 100000 1, loopI32 100000 1)
  print (map (uncurry divs) [(-127, -1), (-128, 3), (127, -2), (-7, 2), (100, 7), (-128, 127)])
  print (map (uncurry divsW) [(65535, 1), (65535, 256), (1000, 7)])
  print (hashBytes (map fromIntegral [0 .. 1000 :: Int]))
  print (cmpCount 5000)
  print [(x + y, x - y, x * y) | x <- [126, 127, -128 :: Int8], y <- [1, 2, -1]]
  print [(x + y, x - y, x * y) | x <- [254, 255, 0 :: Word8], y <- [1, 2, 255]]
  print [x `shiftL` k | x <- [0x81 :: Word8, 0x7f], k <- [0, 1, 7]]
  print [x `shiftR` k | x <- [-128 :: Int8, -1, 64], k <- [0, 1, 7]]
  print [x `shiftL` k | x <- [0x4001 :: Int16, -1], k <- [1, 14, 15]]
  print (sum [fromIntegral i :: Word16 | i <- [1 .. 100000 :: Int]], sum [fromIntegral i :: Int32 | i <- [1 .. 100000 :: Int]])
