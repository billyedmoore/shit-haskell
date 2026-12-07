{-# LANGUAGE BangPatterns, MagicHash, UnboxedTuples #-}
-- End-to-end regression test for Wave-3 fast NumOp, IntegerOp, and parallel GC paths:
-- element accesses (aligned & unaligned ByteArray#/Addr#), wide/pair arithmetic,
-- sized bit ops, Float# ops/casts, Addr#/MutVar# atomics, Integer bitwise/gcd/log2/popCount,
-- and a multi-megabyte live heap to exercise parallel GC evacuation & work splitting.
import Data.Bits
import Data.IORef
import GHC.Exts
import GHC.IO (IO (..))
import GHC.Num.Integer (integerLog2, integerTestBit)

data MBA = MBA (MutableByteArray# RealWorld)
data BA  = BA  ByteArray#

newPinned :: Int -> Int -> IO MBA
newPinned (I# n) (I# al) = IO $ \s ->
  case newAlignedPinnedByteArray# n al s of (# s', a #) -> (# s', MBA a #)

freezeMBA :: MBA -> IO BA
freezeMBA (MBA a) = IO $ \s ->
  case unsafeFreezeByteArray# a s of (# s', b #) -> (# s', BA b #)

testByteArrayAndAddr :: IO ()
testByteArrayAndAddr = do
  mba@(MBA a) <- newPinned 64 16
  isPin <- IO $ \s -> (# s, I# (isMutableByteArrayPinned# a) #)
  IO $ \s -> (# setAddrRange# (mutableByteArrayContents# a) 64# 0# s, () #)
  -- Write signed 8/16/32/64 values via ByteArray# and read back via both ByteArray# & Addr#
  IO $ \s -> (# writeInt8Array# a 0# (intToInt8# (-42#)) s, () #)
  IO $ \s -> (# writeInt16Array# a 1# (intToInt16# (-12345#)) s, () #)
  IO $ \s -> (# writeInt32Array# a 1# (intToInt32# (-1000000000#)) s, () #)
  IO $ \s -> (# writeWord32Array# a 2# (wordToWord32# 0xdeadbeef##) s, () #)
  IO $ \s -> (# writeFloatArray# a 3# 3.5# s, () #)
  IO $ \s -> (# writeDoubleArray# a 2# (-12.25##) s, () #)
  -- Unaligned ByteArray# writes/reads at odd byte offset 25
  IO $ \s -> (# writeWord8ArrayAsInt16# a 25# (intToInt16# (-777#)) s, () #)
  IO $ \s -> (# writeWord8ArrayAsInt32# a 27# (intToInt32# 0x12345678#) s, () #)
  IO $ \s -> (# writeWord8ArrayAsWord64# a 31# (wordToWord64# 0x0123456789abcdef##) s, () #)
  BA ba <- freezeMBA mba
  let addr = byteArrayContents# ba
      r1 = ( I# (int8ToInt# (indexInt8Array# ba 0#))
           , I# (int8ToInt# (indexInt8OffAddr# addr 0#))
           , I# (int16ToInt# (indexInt16Array# ba 1#))
           , I# (int16ToInt# (indexInt16OffAddr# addr 1#))
           )
      r2 = ( I# (int32ToInt# (indexInt32Array# ba 1#))
           , I# (int32ToInt# (indexInt32OffAddr# addr 1#))
           , W# (word32ToWord# (indexWord32Array# ba 2#))
           , W# (word32ToWord# (indexWord32OffAddr# addr 2#))
           )
      r3 = ( F# (indexFloatArray# ba 3#)
           , F# (indexFloatOffAddr# addr 3#)
           , D# (indexDoubleArray# ba 2#)
           , D# (indexDoubleOffAddr# addr 2#)
           )
      r4 = ( I# (int16ToInt# (indexWord8ArrayAsInt16# ba 25#))
           , I# (int32ToInt# (indexWord8ArrayAsInt32# ba 27#))
           , W# (word64ToWord# (indexWord8ArrayAsWord64# ba 31#))
           )
  print (isPin, r1, r2, r3, r4)

testAtomicsAndMutVar :: IO ()
testAtomicsAndMutVar = do
  MBA a <- newPinned 64 8
  let addr = mutableByteArrayContents# a
  IO $ \s -> (# atomicWriteWordAddr# addr 100## s, () #)
  v0 <- IO $ \s -> case fetchAddWordAddr# addr 23## s of (# s', r #) -> (# s', W# r #)
  v1 <- IO $ \s -> case fetchSubWordAddr# addr 3## s of (# s', r #) -> (# s', W# r #)
  v2 <- IO $ \s -> case atomicExchangeWordAddr# addr 55## s of (# s', r #) -> (# s', W# r #)
  v3 <- IO $ \s -> case atomicCasWordAddr# addr 55## 99## s of (# s', r #) -> (# s', W# r #)
  v4 <- IO $ \s -> case atomicReadWordAddr# addr s of (# s', r #) -> (# s', W# r #)
  -- Narrow CAS on Int16 / Int32 array
  IO $ \s -> (# writeInt16Array# a 4# (intToInt16# (-5#)) s, () #)
  c16 <- IO $ \s -> case casInt16Array# a 4# (intToInt16# (-5#)) (intToInt16# 12#) s of
    (# s', r #) -> (# s', I# (int16ToInt# r) #)
  IO $ \s -> (# writeInt32Array# a 4# (intToInt32# 1000#) s, () #)
  c32 <- IO $ \s -> case casInt32Array# a 4# (intToInt32# 1000#) (intToInt32# (-2000#)) s of
    (# s', r #) -> (# s', I# (int32ToInt# r) #)
  print (v0, v1, v2, v3, v4, c16, c32)
  -- atomicModifyIORef' exercises atomicModifyMutVar2#
  ref <- newIORef (0 :: Int)
  let go 0 = readIORef ref
      go n = do
        _ <- atomicModifyIORef' ref (\x -> (x + n, x))
        go (n - 1)
  total <- go 2000
  print total

testWideAndBitOps :: IO ()
testWideAndBitOps = do
  let qrI = case quotRemInt# (-17#) 5# of (# q, r #) -> (I# q, I# r)
      qrW = case quotRemWord# 100## 7## of (# q, r #) -> (W# q, W# r)
      acI = case addIntC# 9223372036854775807# 1# of (# r, c #) -> (I# r, I# c)
      scI = case subIntC# (-9223372036854775808#) 1# of (# r, c #) -> (I# r, I# c)
      pw2 = case plusWord2# 0xffffffffffffffff## 5## of (# hi, lo #) -> (W# hi, W# lo)
      tw2 = case timesWord2# 0x100000000## 0x100000000## of (# hi, lo #) -> (W# hi, W# lo)
      qrw2 = case quotRemWord2# 1## 5## 3## of (# q, r #) -> (W# q, W# r)
      ti2 = case timesInt2# 1000000000000# 1000000000000# of (# n, hi, lo #) -> (I# n, I# hi, I# lo)
      bits = ( W# (popCnt8# 0xff##)
             , W# (popCnt16# 0x0f0f##)
             , W# (clz8# 0x08##)
             , W# (ctz16# 0x0040##)
             , W# (byteSwap16# 0x1234##)
             , W# (byteSwap32# 0x12345678##)
             , W# (bitReverse8# 0xb4##)
             )
      casts = ( D# (castWord64ToDouble# (castDoubleToWord64# (-3.25##)))
              , F# (castWord32ToFloat# (castFloatToWord32# 2.5#))
              )
  print (qrI, qrW, acI, scI, pw2, tw2, qrw2, ti2)
  print (bits, casts)

testIntegerFastPaths :: IO ()
testIntegerFastPaths = do
  let smalls = [0, 1, -1, 42, -42, 1023, -1023, 2^62 - 1, -(2^62)] :: [Integer]
      bigA   = (1 `shiftL` 130) + 0xdeadbeef12345678
      bigB   = (1 `shiftL` 130) - 0x00ff00ff00ff00ff
      negBig = negate bigA
  print [ (x .&. y, x .|. y, xor x y) | x <- [-13, 0, 42, bigA, negBig], y <- [-7, 255, bigB] ]
  print [ (shiftL x k, shiftR x k) | x <- [-13, 42, bigA, negBig], k <- [0, 1, 7, 63, 64, 65] ]
  print [ integerTestBit x k | x <- [-13, 0, 42, bigA, negBig], k <- [0, 1, 3, 63, 64, 130] ]
  print [ popCount x | x <- smalls ++ [bigA, negBig] ]
  print [ integerLog2 x | x <- [1, 2, 3, 1023, 1024, 2^62, bigA] ]
  print (gcd 48 18 :: Integer, gcd (-1071) 462 :: Integer, gcd (bigA * 97) (bigB * 97))
  print (fromInteger (123456789 :: Integer) :: Double, fromInteger bigA :: Double)
  print (encodeFloat (12345 :: Integer) (-3) :: Double, decodeFloat (-12.75 :: Double))

-- Parallel GC stress: build a large live tree with 0-, 1-, 2-, and 3-field constructors
-- so multiple workers split & scan large frontiers.
data Tree = Leaf !Int | Single Tree | Node !Int Tree Tree | Tri Tree Tree Tree

buildTree :: Int -> Int -> Tree
buildTree 0 k = Leaf k
buildTree d k
  | d `rem` 4 == 0 = Single (buildTree (d - 1) (k + 1))
  | d `rem` 4 == 1 = Tri (buildTree (d - 1) k) (Leaf (k + 3)) (buildTree (d - 1) (k + 7))
  | otherwise      = Node k (buildTree (d - 1) (k * 3 + 1)) (buildTree (d - 1) (k * 5 + 2))

sumTree :: Tree -> Int
sumTree (Leaf k) = k
sumTree (Single t) = 1 + sumTree t
sumTree (Node k l r) = k + sumTree l + sumTree r
sumTree (Tri a b c) = sumTree a + sumTree b + sumTree c

testParallelGC :: IO ()
testParallelGC = do
  let !t1 = buildTree 17 1
      !t2 = buildTree 17 2
  print (sumTree t1 + sumTree t2)

main :: IO ()
main = do
  testByteArrayAndAddr
  testAtomicsAndMutVar
  testWideAndBitOps
  testIntegerFastPaths
  testParallelGC
