{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))
import System.Mem (performGC)

data Arr a = Arr (Array# a)
data MArr a = MArr (MutableArray# RealWorld a)
data SArr a = SArr (SmallArray# a)
data SMArr a = SMArr (SmallMutableArray# RealWorld a)

newMA :: Int -> a -> IO (MArr a)
newMA (I# n) x = IO $ \s -> case newArray# n x s of (# s1, a #) -> (# s1, MArr a #)

writeMA :: MArr a -> Int -> a -> IO ()
writeMA (MArr a) (I# i) x = IO $ \s -> (# writeArray# a i x s, () #)

readMA :: MArr a -> Int -> IO a
readMA (MArr a) (I# i) = IO $ \s -> readArray# a i s

casMA :: MArr a -> Int -> a -> a -> IO (Bool, a)
casMA (MArr a) (I# i) old new = IO $ \s ->
  case casArray# a i old new s of (# s1, ok, v #) -> (# s1, (I# ok == 0, v) #)

freezeMA :: MArr a -> IO (Arr a)
freezeMA (MArr a) = IO $ \s -> case unsafeFreezeArray# a s of (# s1, fa #) -> (# s1, Arr fa #)

indexA :: Arr a -> Int -> a
indexA (Arr a) (I# i) = case indexArray# a i of (# x #) -> x

newSMA :: Int -> a -> IO (SMArr a)
newSMA (I# n) x = IO $ \s -> case newSmallArray# n x s of (# s1, a #) -> (# s1, SMArr a #)

writeSMA :: SMArr a -> Int -> a -> IO ()
writeSMA (SMArr a) (I# i) x = IO $ \s -> (# writeSmallArray# a i x s, () #)

shrinkSMA :: SMArr a -> Int -> IO ()
shrinkSMA (SMArr a) (I# n) = IO $ \s -> (# shrinkSmallMutableArray# a n s, () #)

casSMA :: SMArr a -> Int -> a -> a -> IO (Bool, a)
casSMA (SMArr a) (I# i) old new = IO $ \s ->
  case casSmallArray# a i old new s of (# s1, ok, v #) -> (# s1, (I# ok == 0, v) #)

freezeSMA :: SMArr a -> IO (SArr a)
freezeSMA (SMArr a) = IO $ \s -> case unsafeFreezeSmallArray# a s of (# s1, fa #) -> (# s1, SArr fa #)

sizeSA :: SArr a -> Int
sizeSA (SArr a) = I# (sizeofSmallArray# a)

indexSA :: SArr a -> Int -> a
indexSA (SArr a) (I# i) = case indexSmallArray# a i of (# x #) -> x

main :: IO ()
main = do
  let initVal = "init"
  ma <- newMA 8 initVal
  performGC
  -- Mutate old-gen MutableArray# with freshly allocated nursery strings
  mapM_ (\i -> writeMA ma i ("elem-" ++ show (i * 10))) [0..6]
  (ok1, v1) <- casMA ma 7 initVal "cas-ok"
  (ok2, v2) <- casMA ma 7 initVal "cas-fail"
  performGC
  fa <- freezeMA ma
  print (ok1, v1, ok2, v2)
  print [indexA fa i | i <- [0..7]]
  -- SmallArray# + shrink + CAS + GC
  let sInit = "s0"
  sma <- newSMA 10 sInit
  performGC
  mapM_ (\i -> writeSMA sma i ("small-" ++ show i)) [0..4]
  (sok1, sv1) <- casSMA sma 5 sInit "scas-ok"
  shrinkSMA sma 6
  performGC
  fsa <- freezeSMA sma
  print (sok1, sv1, sizeSA fsa)
  print [indexSA fsa i | i <- [0..5]]
