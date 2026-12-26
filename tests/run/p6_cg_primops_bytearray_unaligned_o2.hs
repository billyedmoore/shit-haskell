{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts
import GHC.IO (IO(..))

main :: IO ()
main = IO $ \s0 ->
  case newByteArray# 64# s0 of
    (# s1, mba #) ->
      case setByteArray# mba 0# 64# 0# s1 of
        s2 ->
          case writeInt8Array# mba 1# (intToInt8# (-42#)) s2 of
            s3 ->
              case writeWord16Array# mba 1# (wordToWord16# 0x1234##) s3 of
                s4 ->
                  case writeInt32Array# mba 2# (intToInt32# (-123456#)) s4 of
                    s5 ->
                      case writeDoubleArray# mba 3# 3.25## s5 of
                        s6 ->
                          case unsafeFreezeByteArray# mba s6 of
                            (# s7, ba #) ->
                              let i8  = I# (int8ToInt# (indexInt8Array# ba 1#))
                                  w16 = W# (word16ToWord# (indexWord16Array# ba 1#))
                                  i32 = I# (int32ToInt# (indexInt32Array# ba 2#))
                                  d   = D# (indexDoubleArray# ba 3#)
                                  cmp = I# (compareByteArrays# ba 0# ba 0# 64#)
                              in case print (i8, w16, i32, d, cmp) of
                                   IO act -> act s7
