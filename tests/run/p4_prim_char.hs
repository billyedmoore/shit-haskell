{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr(..))

main :: IO ()
main = do
  print (I# (neChar# 'a'# 'b'#), I# (neChar# 'a'# 'a'#))
  print (I# (leChar# 'a'# 'a'#), I# (leChar# 'b'# 'a'#))
  print (I# (gtChar# 'z'# 'a'#), I# (geChar# 'm'# 'm'#))
  res <- IO $ \s0 ->
    case newByteArray# 16# s0 of
      (# s1, mba #) ->
        let s2 = writeCharArray# mba 0# 'H'# s1
            s3 = writeCharArray# mba 1# 'i'# s2
            s4 = writeWideCharArray# mba 1# '\x03BB'# s3
        in case readWideCharArray# mba 1# s4 of
             (# s5, wc #) ->
               case unsafeFreezeByteArray# mba s5 of
                 (# s6, ba #) ->
                   let c0 = indexCharArray# ba 0#
                       c1 = indexCharArray# ba 1#
                       w1 = indexWideCharArray# ba 1#
                   in (# s6, (C# c0, C# c1, C# wc, C# w1) #)
  print res
  allocaBytes 16 $ \(Ptr addr) -> do
    c <- IO $ \s0 ->
      let s1 = writeWideCharOffAddr# addr 0# '\x2603'# s0
      in (# s1, C# (indexWideCharOffAddr# addr 0#) #)
    print c
