{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))

-- Covers Array#/MutableArray#, SmallArray#/SmallMutableArray# (copy/clone/
-- shrink/cas), MutVar# (atomicModifyMutVar2#/casMutVar#/sameMutVar#), and
-- unsafePtrEquality#.

main :: IO ()
main = IO $ \s0 ->
  case newSmallArray# 5# "init" s0 of { (# s1, sma #) ->
  case writeSmallArray# sma 1# "one" s1 of { s2 ->
  case writeSmallArray# sma 2# "two" s2 of { s3 ->
  case readSmallArray# sma 1# s3 of { (# s4, cur1 #) ->
  case casSmallArray# sma 1# cur1 "ONE" s4 of { (# s5, okCas, _ #) ->
  case shrinkSmallMutableArray# sma 3# s5 of { s6 ->
  case cloneSmallMutableArray# sma 0# 3# s6 of { (# s7, sma2 #) ->
  case writeSmallArray# sma2 0# "cloned" s7 of { s8 ->
  case unsafeFreezeSmallArray# sma s8 of { (# s9, sa1 #) ->
  case unsafeFreezeSmallArray# sma2 s9 of { (# s10, sa2 #) ->
  case newMutVar# (10 :: Int) s10 of { (# s11, mv1 #) ->
  case newMutVar# (10 :: Int) s11 of { (# s12, mv2 #) ->
  case atomicModifyMutVar2# mv1 (\x -> (x + 5, x * 2)) s12 of { (# s13, oldV, resPair #) ->
  case readMutVar# mv1 s13 of { (# s14, curV #) ->
  case casMutVar# mv1 curV 99 s14 of { (# s15, casFail, _ #) ->
  case readMutVar# mv1 s15 of { (# s16, afterV #) ->
  let same11 = I# (sameMutVar# mv1 mv1)
      same12 = I# (sameMutVar# mv1 mv2)
      sz1    = I# (sizeofSmallArray# sa1)
      sz2    = I# (sizeofSmallArray# sa2)
      a1     = [case indexSmallArray# sa1 i of (# x #) -> x | I# i <- [0..2]]
      a2     = [case indexSmallArray# sa2 i of (# x #) -> x | I# i <- [0..2]]
  in unIO (do
       print (I# okCas, sz1, sz2)
       print a1
       print a2
       print (same11, same12)
       print (oldV, snd resPair, I# casFail, afterV)) s16
  }}}}}}}}}}}}}}}}
  where
    unIO (IO f) = f
