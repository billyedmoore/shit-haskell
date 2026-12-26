{-# LANGUAGE BangPatterns #-}
module Main where

import Data.IORef
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (performGC)

{-# NOINLINE globalCounter #-}
globalCounter :: IORef Int
globalCounter = unsafePerformIO (newIORef 0)

{-# NOINLINE tickWith #-}
tickWith :: Int -> Int
tickWith x = unsafePerformIO $ do
  modifyIORef' globalCounter (+ 1)
  pure (x * 10)

-- Must NOT float `tickWith x` out of `\x -> ...` since it depends on x
{-# NOINLINE applyTwice #-}
applyTwice :: (Int -> Int) -> Int -> (Int, Int)
applyTwice f x = (f x, f (x + 1))

-- Constant CAF with NOINLINE must be evaluated at most once and shared
{-# NOINLINE sharedConst #-}
sharedConst :: Int
sharedConst = unsafePerformIO $ do
  modifyIORef' globalCounter (+ 100)
  pure 777

-- Lambda capturing a shared thunk computed once per outer call
{-# NOINLINE makeAdder #-}
makeAdder :: Int -> (Int -> Int)
makeAdder n =
  let !base = sum [1 .. n]
  in \k -> base + k

main :: IO ()
main = do
  let (a, b) = applyTwice tickWith 3
  let c1 = sharedConst + a
  performGC
  let c2 = sharedConst + b
  let add10 = makeAdder 10
  performGC
  let r = (add10 1, add10 2, c1, c2)
  cnt <- r `seq` readIORef globalCounter
  print (r, cnt)
