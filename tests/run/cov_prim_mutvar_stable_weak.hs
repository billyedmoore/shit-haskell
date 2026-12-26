{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))
import Foreign.StablePtr
import System.Mem (performGC)
import System.Mem.Weak (mkWeakPtr, deRefWeak, finalize)
import Data.IORef (newIORef, readIORef, writeIORef)

data MV a = MV (MutVar# RealWorld a)

newMV :: a -> IO (MV a)
newMV x = IO $ \s -> case newMutVar# x s of (# s1, mv #) -> (# s1, MV mv #)

readMV :: MV a -> IO a
readMV (MV mv) = IO $ \s -> readMutVar# mv s

casMV :: MV a -> a -> a -> IO (Bool, a)
casMV (MV mv) old new = IO $ \s ->
  case casMutVar# mv old new s of (# s1, ok, v #) -> (# s1, (I# ok == 0, v) #)

sameMV :: MV a -> MV a -> Bool
sameMV (MV a) (MV b) = isTrue# (sameMutVar# a b)

main :: IO ()
main = do
  let v0 = "zero"
  mv1 <- newMV v0
  mv2 <- newMV v0
  print (sameMV mv1 mv1, sameMV mv1 mv2)
  (ok1, cur1) <- casMV mv1 v0 "one"
  (ok2, cur2) <- casMV mv1 v0 "two"
  val <- readMV mv1
  print (ok1, cur1, ok2, cur2, val)
  let payload = ([1..20 :: Int], "stable-payload")
  sp <- newStablePtr payload
  let rawPtr = castStablePtrToPtr sp
      sp2 = castPtrToStablePtr rawPtr :: StablePtr ([Int], String)
  performGC
  res <- deRefStablePtr sp2
  print (sum (fst res), snd res)
  freeStablePtr sp2
  finLog <- newIORef "not-finalized"
  let key = "live-key"
  wk <- mkWeakPtr key (Just (writeIORef finLog "finalized"))
  before <- deRefWeak wk
  finalize wk
  after <- deRefWeak wk
  logVal <- readIORef finLog
  print (before, after, logVal, key)
