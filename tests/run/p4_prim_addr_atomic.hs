{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr(..))

main :: IO ()
main = allocaBytes 64 $ \(Ptr addr) -> do
  r8 <- IO $ \s0 ->
    let s1 = writeWord8OffAddr# addr 0# (wordToWord8# 10##) s0
    in case atomicCasWord8Addr# addr (wordToWord8# 10##) (wordToWord8# 25##) s1 of
         (# s2, o1 #) ->
           case atomicCasWord8Addr# addr (wordToWord8# 10##) (wordToWord8# 99##) s2 of
             (# s3, o2 #) ->
               (# s3, (W# (word8ToWord# o1), W# (word8ToWord# o2)) #)
  print r8
  r16 <- IO $ \s0 ->
    let s1 = writeWord16OffAddr# addr 0# (wordToWord16# 300##) s0
    in case atomicCasWord16Addr# addr (wordToWord16# 300##) (wordToWord16# 450##) s1 of
         (# s2, o1 #) ->
           case readWord16OffAddr# addr 0# s2 of
             (# s3, cur #) ->
               (# s3, (W# (word16ToWord# o1), W# (word16ToWord# cur)) #)
  print r16
  r32 <- IO $ \s0 ->
    let s1 = writeWord32OffAddr# addr 0# (wordToWord32# 70000##) s0
    in case atomicCasWord32Addr# addr (wordToWord32# 70000##) (wordToWord32# 80000##) s1 of
         (# s2, o1 #) ->
           case readWord32OffAddr# addr 0# s2 of
             (# s3, cur #) ->
               (# s3, (W# (word32ToWord# o1), W# (word32ToWord# cur)) #)
  print r32
  r64 <- IO $ \s0 ->
    let s1 = writeWord64OffAddr# addr 0# (wordToWord64# 900000##) s0
    in case atomicCasWord64Addr# addr (wordToWord64# 900000##) (wordToWord64# 1000000##) s1 of
         (# s2, o1 #) ->
           case readWord64OffAddr# addr 0# s2 of
             (# s3, cur #) ->
               (# s3, (W# (word64ToWord# o1), W# (word64ToWord# cur)) #)
  print r64
  rf <- IO $ \s0 ->
    let s1 = writeWordOffAddr# addr 0# 0xf0## s0
    in case fetchOrWordAddr# addr 0x0a## s1 of
         (# s2, v1 #) ->
           case fetchAndWordAddr# addr 0x3f## s2 of
             (# s3, v2 #) ->
               case fetchXorWordAddr# addr 0x15## s3 of
                 (# s4, v3 #) ->
                   case fetchNandWordAddr# addr 0x0f## s4 of
                     (# s5, v4 #) ->
                       case readWordOffAddr# addr 0# s5 of
                         (# s6, fin #) ->
                           (# s6, (W# v1, W# v2, W# v3, W# v4, W# (and# fin 0xff##)) #)
  print rf
