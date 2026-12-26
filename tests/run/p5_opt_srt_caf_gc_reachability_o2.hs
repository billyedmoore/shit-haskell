{-# LANGUAGE BangPatterns #-}
module Main where

import Data.IORef
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (performGC)
import System.Mem.Weak (mkWeakPtr, deRefWeak)

{-# NOINLINE cafRef #-}
cafRef :: IORef [Int]
cafRef = unsafePerformIO (newIORef [1, 2, 3])

{-# NOINLINE cafKey #-}
cafKey :: String
cafKey = "persistent-caf-key-" ++ show (42 :: Int)

{-# NOINLINE cafWeak #-}
cafWeak :: IO (Maybe String)
cafWeak = do
  w <- mkWeakPtr cafKey Nothing
  performGC
  deRefWeak w

{-# NOINLINE indirectRead #-}
indirectRead :: Int -> IO Int
indirectRead k = do
  modifyIORef' cafRef (k :)
  xs <- readIORef cafRef
  pure (sum xs)

{-# NOINLINE makeThunkViaCaf #-}
makeThunkViaCaf :: () -> IO (Int, Maybe String)
makeThunkViaCaf () = do
  s <- indirectRead 10
  performGC
  w <- cafWeak
  pure (s, w)

main :: IO ()
main = do
  let f = makeThunkViaCaf
  performGC
  -- Allocate garbage to force multiple GCs before invoking closure referencing CAF SRTs
  let !_ = sum [1 .. 50000 :: Int]
  performGC
  (s1, w1) <- f ()
  performGC
  (s2, w2) <- f ()
  print (s1, w1, s2, w2)
