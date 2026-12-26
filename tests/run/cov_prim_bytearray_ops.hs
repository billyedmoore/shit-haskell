{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))
import GHC.Word (Word8(..))

data BA = BA ByteArray#
data MBA = MBA (MutableByteArray# RealWorld)

newMBA :: Int -> IO MBA
newMBA (I# n) = IO $ \s -> case newByteArray# n s of (# s1, m #) -> (# s1, MBA m #)

writeW8 :: MBA -> Int -> Word8 -> IO ()
writeW8 (MBA m) (I# i) (W8# w) = IO $ \s -> (# writeWord8Array# m i w s, () #)

readW8 :: MBA -> Int -> IO Word8
readW8 (MBA m) (I# i) = IO $ \s -> case readWord8Array# m i s of (# s1, w #) -> (# s1, W8# w #)

setBA :: MBA -> Int -> Int -> Int -> IO ()
setBA (MBA m) (I# off) (I# len) (I# c) = IO $ \s -> (# setByteArray# m off len c s, () #)

copyMBA :: MBA -> Int -> MBA -> Int -> Int -> IO ()
copyMBA (MBA src) (I# so) (MBA dst) (I# doff) (I# len) =
  IO $ \s -> (# copyMutableByteArray# src so dst doff len s, () #)

shrinkMBA :: MBA -> Int -> IO ()
shrinkMBA (MBA m) (I# n) = IO $ \s -> (# shrinkMutableByteArray# m n s, () #)

freezeBA :: MBA -> IO BA
freezeBA (MBA m) = IO $ \s -> case unsafeFreezeByteArray# m s of (# s1, ba #) -> (# s1, BA ba #)

sizeBA :: BA -> Int
sizeBA (BA b) = I# (sizeofByteArray# b)

indexW8 :: BA -> Int -> Word8
indexW8 (BA b) (I# i) = W8# (indexWord8Array# b i)

cmpBA :: BA -> Int -> BA -> Int -> Int -> Int
cmpBA (BA a) (I# oa) (BA b) (I# ob) (I# n) =
  let r = I# (compareByteArrays# a oa b ob n)
  in signum r

main :: IO ()
main = do
  m1 <- newMBA 16
  setBA m1 0 16 65
  mapM_ (\i -> writeW8 m1 i (fromIntegral (10 + i))) [0..7]
  copyMBA m1 0 m1 2 6
  bytes1 <- mapM (readW8 m1) [0..9]
  print bytes1
  shrinkMBA m1 10
  b1 <- freezeBA m1
  print (sizeBA b1, [indexW8 b1 i | i <- [0..9]])
  m2 <- newMBA 10
  mapM_ (\i -> writeW8 m2 i (indexW8 b1 i)) [0..9]
  writeW8 m2 5 200
  b2 <- freezeBA m2
  print (cmpBA b1 0 b2 0 5, cmpBA b1 0 b2 0 10, cmpBA b2 0 b1 0 10)
