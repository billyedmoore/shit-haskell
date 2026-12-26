{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts
import GHC.IO (IO(..))

main :: IO ()
main = do
  res <- IO $ \s0 ->
    case newPinnedByteArray# 32# s0 of
      (# s1, mba1 #) ->
        case setByteArray# mba1 0# 32# 0# s1 of
          s2 -> case writeInt32Array# mba1 0# (intToInt32# 10#) s2 of
            s3 -> case writeInt32Array# mba1 1# (intToInt32# 20#) s3 of
              s4 -> case newByteArray# 32# s4 of
                (# s5, mba2 #) ->
                  case copyMutableByteArray# mba1 0# mba2 0# 32# s5 of
                    s6 -> case unsafeFreezeByteArray# mba1 s6 of
                      (# s7, ba1 #) -> case unsafeFreezeByteArray# mba2 s7 of
                        (# s8, ba2 #) ->
                          let cmp = compareByteArrays# ba1 0# ba2 0# 32#
                              v0  = int32ToInt# (indexInt32Array# ba2 0#)
                              v1  = int32ToInt# (indexInt32Array# ba2 1#)
                              pin = isByteArrayPinned# ba1
                          in (# s8, (I# cmp, I# v0, I# v1, I# pin) #)
  print res
