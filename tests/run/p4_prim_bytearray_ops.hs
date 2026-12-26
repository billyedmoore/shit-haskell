{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))

main :: IO ()
main = do
  res <- IO $ \s0 ->
    case newByteArray# 64# s0 of
      (# s1, mba #) ->
        let sz = sizeofMutableByteArray# mba
            s2 = writeWordArray# mba 0# 12345## s1
            s3 = writeWord16Array# mba 4# (wordToWord16# 513##) s2
            s4 = writeWord32Array# mba 3# (wordToWord32# 98765##) s3
            s5 = writeWord64Array# mba 2# (wordToWord64# 777777##) s4
            s6 = writeInt64Array# mba 3# (intToInt64# (-888888#)) s5
            s7 = writeDoubleArray# mba 4# 3.5## s6
        in case readWordArray# mba 0# s7 of
             (# s8, rw #) ->
               case readWord16Array# mba 4# s8 of
                 (# s9, rw16 #) ->
                   case readWord32Array# mba 3# s9 of
                     (# s10, rw32 #) ->
                       case readWord64Array# mba 2# s10 of
                         (# s11, rw64 #) ->
                           case readInt64Array# mba 3# s11 of
                             (# s12, ri64 #) ->
                               case readDoubleArray# mba 4# s12 of
                                 (# s13, rd #) ->
                                   let s14 = copyMutableByteArrayNonOverlapping# mba 16# mba 40# 8# s13
                                   in case unsafeFreezeByteArray# mba s14 of
                                        (# s15, ba #) ->
                                          let iw16 = indexWord16Array# ba 4#
                                              iw64 = indexWord64Array# ba 2#
                                              icopy = indexWord64Array# ba 5#
                                              ii64 = indexInt64Array# ba 3#
                                          in case unsafeThawByteArray# ba s15 of
                                               (# s16, mba2 #) ->
                                                 let s17 = writeWordArray# mba2 0# 99999## s16
                                                 in case readWordArray# mba2 0# s17 of
                                                      (# s18, rw2 #) ->
                                                        (# s18
                                                         , ( I# sz
                                                           , W# rw
                                                           , W# (word16ToWord# rw16)
                                                           , W# (word32ToWord# rw32)
                                                           , W# (word64ToWord# rw64)
                                                           , I# (int64ToInt# ri64)
                                                           , D# rd
                                                           , W# (word16ToWord# iw16)
                                                           , W# (word64ToWord# iw64)
                                                           , W# (word64ToWord# icopy)
                                                           , I# (int64ToInt# ii64)
                                                           , W# rw2
                                                           ) #)
  print res
