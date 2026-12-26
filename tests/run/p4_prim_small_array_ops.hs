{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))

main :: IO ()
main = do
  res <- IO $ \s0 ->
    case newSmallArray# 4# (0 :: Int) s0 of
      (# s1, ma1 #) ->
        let sz = sizeofSmallMutableArray# ma1
            s2 = writeSmallArray# ma1 0# 10 s1
            s3 = writeSmallArray# ma1 1# 20 s2
            s4 = writeSmallArray# ma1 2# 30 s3
            s5 = writeSmallArray# ma1 3# 40 s4
        in case freezeSmallArray# ma1 0# 4# s5 of
             (# s6, arr #) ->
               let arrSlice = cloneSmallArray# arr 1# 2#
                   (# x0 #) = indexSmallArray# arrSlice 0#
                   (# x1 #) = indexSmallArray# arrSlice 1#
               in case thawSmallArray# arr 0# 4# s6 of
                    (# s7, ma2 #) ->
                      case cloneSmallMutableArray# ma2 1# 3# s7 of
                        (# s8, ma3 #) ->
                          let s9 = copySmallArray# arr 2# ma2 0# 2# s8
                              s10 = copySmallMutableArray# ma3 0# ma2 2# 2# s9
                          in case readSmallArray# ma2 0# s10 of
                               (# s11, v0 #) ->
                                 case readSmallArray# ma2 2# s11 of
                                   (# s12, v2 #) ->
                                     case unsafeThawSmallArray# arrSlice s12 of
                                       (# s13, ma4 #) ->
                                         let s14 = writeSmallArray# ma4 0# 99 s13
                                         in case readSmallArray# ma4 0# s14 of
                                              (# s15, vz #) ->
                                                (# s15, (I# sz, x0, x1, v0, v2, vz) #)
  print res
