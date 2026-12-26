{-# LANGUAGE ForeignFunctionInterface, MagicHash, UnboxedTuples #-}
module Main (main) where

import Data.IORef (newIORef, readIORef, writeIORef)
import Foreign.C.Types (CInt(..))
import qualified Foreign.Concurrent as FC
import Foreign.ForeignPtr
import Foreign.Marshal.Alloc (mallocBytes, finalizerFree)
import Foreign.Ptr (Ptr(..), FunPtr(..))
import Foreign.Storable (peek, poke)
import GHC.Exts
import GHC.IO (IO(..))
import System.Mem (getAllocationCounter, setAllocationCounter, performGC)

data WeakBox a = WeakBox (Weak# a)

main :: IO ()
main = do
  -- getThreadAllocationCounter# / setThreadAllocationCounter#
  setAllocationCounter 100000000
  c1 <- getAllocationCounter
  print (c1 > 0 && c1 <= 100000000)
  setAllocationCounter (-5000)
  c2 <- getAllocationCounter
  print (c2 <= -5000)
  setAllocationCounter 100000000

  -- ForeignPtr with C finalizerFree (exercises addCFinalizerToWeak#)
  p <- mallocBytes 16 :: IO (Ptr CInt)
  poke p 77
  fp <- newForeignPtr finalizerFree p
  v <- withForeignPtr fp peek
  print v

  -- Foreign.Concurrent.newForeignPtr with Haskell finalizer
  ref <- newIORef (0 :: Int)
  p2 <- mallocBytes 8 :: IO (Ptr CInt)
  poke p2 55
  fp2 <- FC.newForeignPtr p2 (writeIORef ref 1)
  v2 <- withForeignPtr fp2 peek
  finalizeForeignPtr fp2
  ran <- readIORef ref
  print (v2, ran)

  -- Direct addCFinalizerToWeak# with genuine C finalizerFree on a malloc'd pointer
  bufPtr <- mallocBytes 16 :: IO (Ptr CInt)
  poke bufPtr 88
  let key = Just (42 :: Int)
  (WeakBox wk, ok) <- IO $ \s -> case mkWeak# key () (\s1 -> (# s1, () #)) s of
    (# s1, wk0 #) ->
      case addCFinalizerToWeak#
             (case finalizerFree of FunPtr f -> f)
             (case bufPtr of Ptr a -> a)
             0#
             nullAddr#
             wk0
             s1 of
        (# s2, ok0 #) -> (# s2, (WeakBox wk0, I# ok0) #)
  print ok
  -- Key is still alive while referenced below, so bufPtr is not freed yet
  alive <- IO $ \s -> case deRefWeak# wk s of
    (# s1, flg, _ #) -> (# s1, I# flg #)
  bv <- peek bufPtr
  print (key, alive, bv)
  performGC
