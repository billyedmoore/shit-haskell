{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))

main :: IO ()
main = do
  res <- IO $ \s0 ->
    case newArray# 4# "init" s0 of
      (# s1, ma1 #) ->
        let s2 = writeArray# ma1 0# "a" s1
            s3 = writeArray# ma1 1# "b" s2
            s4 = writeArray# ma1 2# "c" s3
            s5 = writeArray# ma1 3# "d" s4
        in case freezeArray# ma1 0# 4# s5 of
             (# s6, arr #) ->
               let arrSlice = cloneArray# arr 1# 2#
                   (# x0 #) = indexArray# arrSlice 0#
                   (# x1 #) = indexArray# arrSlice 1#
               in case thawArray# arr 0# 4# s6 of
                    (# s7, ma2 #) ->
                      case cloneMutableArray# ma2 1# 3# s7 of
                        (# s8, ma3 #) ->
                          let s9 = copyArray# arr 2# ma2 0# 2# s8
                              s10 = copyMutableArray# ma3 0# ma2 2# 2# s9
                          in case readArray# ma2 0# s10 of
                               (# s11, v0 #) ->
                                 case readArray# ma2 2# s11 of
                                   (# s12, v2 #) ->
                                     case unsafeThawArray# arrSlice s12 of
                                       (# s13, ma4 #) ->
                                         let s14 = writeArray# ma4 0# "Z" s13
                                         in case readArray# ma4 0# s14 of
                                              (# s15, vz #) ->
                                                (# s15, (x0, x1, v0, v2, vz) #)
  print res
