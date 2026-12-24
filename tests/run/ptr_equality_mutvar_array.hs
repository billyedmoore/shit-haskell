{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import Data.IORef
import GHC.Exts
import GHC.IO (IO(..))

main :: IO ()
main = do
  r1 <- newIORef (10 :: Int)
  r2 <- newIORef (10 :: Int)
  let r1alias = r1
  print (r1 == r1alias)
  print (r1 == r2)
  -- Direct primop checks on MutVar#
  same1 <- IO $ \s -> (# s, isTrue# (reallyUnsafePtrEquality# r1 r1alias) #)
  same2 <- IO $ \s -> (# s, isTrue# (reallyUnsafePtrEquality# r1 r2) #)
  print (same1, same2)
  -- atomicModifyIORef' exercises casMutVar#
  old <- atomicModifyIORef' r1 (\x -> (x + 5, x))
  cur <- readIORef r1
  print (old, cur)
  -- MutableArray# pointer equality via reallyUnsafePtrEquality#
  (arrSame, arrDiff) <- IO $ \s0 ->
    case newArray# 2# (0 :: Int) s0 of
      (# s1, a1 #) -> case newArray# 2# (0 :: Int) s1 of
        (# s2, a2 #) ->
          (# s2, (isTrue# (reallyUnsafePtrEquality# a1 a1), isTrue# (reallyUnsafePtrEquality# a1 a2)) #)
  print (arrSame, arrDiff)
