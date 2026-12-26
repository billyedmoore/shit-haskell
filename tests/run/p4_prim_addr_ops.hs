{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr(..))

main :: IO ()
main = allocaBytes 64 $ \(Ptr a1) -> allocaBytes 64 $ \(Ptr a2) -> do
  res <- IO $ \s0 ->
    let s1 = writeIntOffAddr# a1 0# 111# s0
        s2 = writeWordOffAddr# a1 1# 222## s1
        s3 = writeWord16OffAddr# a1 8# (wordToWord16# 0x1234##) s2
        s4 = writeWord64OffAddr# a1 3# (wordToWord64# 444444##) s3
        s5 = writeInt64OffAddr# a1 4# (intToInt64# (-555555#)) s4
        s6 = writeAddrOffAddr# a1 5# a2 s5
        s7 = copyAddrToAddr# a1 a2 64# s6
        s8 = copyAddrToAddrNonOverlapping# a2 (plusAddr# a1 0#) 8# s7
    in case readWord64OffAddr# a2 3# s8 of
         (# s9, rw64 #) ->
           case readInt64OffAddr# a2 4# s9 of
             (# s10, ri64 #) ->
               case readAddrOffAddr# a2 5# s10 of
                 (# s11, ra #) ->
                   case readWord8OffAddrAsWord16# a2 16# s11 of
                     (# s12, unal16 #) ->
                       case newByteArray# 32# s12 of
                         (# s13, mba #) ->
                           let s14 = copyAddrToByteArray# a2 mba 0# 32# s13
                               s15 = copyMutableByteArrayToAddr# mba 0# a1 32# s14
                           in case unsafeFreezeByteArray# mba s15 of
                                (# s16, ba #) ->
                                  let s17 = copyByteArrayToAddr# ba 0# a2 32# s16
                                  in (# s17
                                      , ( I# (indexIntOffAddr# a2 0#)
                                        , W# (indexWordOffAddr# a2 1#)
                                        , W# (word16ToWord# (indexWord16OffAddr# a2 8#))
                                        , W# (word64ToWord# (indexWord64OffAddr# a2 3#))
                                        , W# (word64ToWord# rw64)
                                        , I# (int64ToInt# (indexInt64OffAddr# a2 4#))
                                        , I# (int64ToInt# ri64)
                                        , I# (eqAddr# ra a2)
                                        , I# (eqAddr# (indexAddrOffAddr# a2 5#) a2)
                                        , W# (word16ToWord# unal16)
                                        , I# (indexIntOffAddr# a1 0#)
                                        ) #)
  print res
