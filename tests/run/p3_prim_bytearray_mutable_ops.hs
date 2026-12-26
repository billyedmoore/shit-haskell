{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))
import GHC.Int
import GHC.Word

-- Covers MutableByteArray#/ByteArray# allocation (pinned/aligned/unpinned),
-- resize/shrink, set/copy/compare, typed element reads/writes, and atomic
-- IntArray primops (casIntArray#, fetchAddIntArray#).

main :: IO ()
main = IO $ \s0 ->
  case newByteArray# 32# s0 of { (# s1, mba #) ->
  case setByteArray# mba 0# 32# 0# s1 of { s2 ->
  case writeInt16Array# mba 0# (intToInt16# (-1234#)) s2 of { s3 ->
  case writeWord32Array# mba 1# (wordToWord32# 0xDEADBEEF##) s3 of { s4 ->
  case writeDoubleArray# mba 1# 3.25## s4 of { s5 ->
  case writeIntArray# mba 2# 10# s5 of { s6 ->
  case fetchAddIntArray# mba 2# 5# s6 of { (# s7, oldAdd #) ->
  case casIntArray# mba 2# 15# 99# s7 of { (# s8, oldCas1 #) ->
  case casIntArray# mba 2# 15# 100# s8 of { (# s9, oldCas2 #) ->
  case readIntArray# mba 2# s9 of { (# s10, finalInt #) ->
  case newAlignedPinnedByteArray# 64# 16# s10 of { (# s11, pba #) ->
  case copyMutableByteArray# mba 0# pba 0# 32# s11 of { s12 ->
  case shrinkMutableByteArray# pba 24# s12 of { s13 ->
  case resizeMutableByteArray# mba 48# s13 of { (# s14, mba2 #) ->
  case unsafeFreezeByteArray# mba2 s14 of { (# s15, ba1 #) ->
  case unsafeFreezeByteArray# pba s15 of { (# s16, ba2 #) ->
  let pinned1 = I# (isByteArrayPinned# ba1)
      pinned2 = I# (isByteArrayPinned# ba2)
      sz1     = I# (sizeofByteArray# ba1)
      sz2     = I# (sizeofByteArray# ba2)
      v16     = I# (int16ToInt# (indexInt16Array# ba1 0#))
      v32     = W# (word32ToWord# (indexWord32Array# ba1 1#))
      vd      = D# (indexDoubleArray# ba1 1#)
      cmp     = I# (compareByteArrays# ba1 0# ba2 0# 24#)
  in case unIO (do
        print (pinned1, pinned2, sz1, sz2)
        print (v16, v32, vd)
        print (I# oldAdd, I# oldCas1, I# oldCas2, I# finalInt)
        print (cmp == 0)) s16 of
       res -> res
  }}}}}}}}}}}}}}}}
  where
    unIO (IO f) = f
