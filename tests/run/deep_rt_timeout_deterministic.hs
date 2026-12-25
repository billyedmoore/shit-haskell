module Main where

import Control.Concurrent (MVar, newEmptyMVar, takeMVar)
import Control.Exception (bracket)
import Data.IORef (newIORef, readIORef, writeIORef)
import System.Timeout (timeout)

main :: IO ()
main = do
  -- Negative timeout: runs without timing out
  rNeg <- timeout (-1) (pure (10 + 32 :: Int))
  print rNeg

  -- Zero timeout: immediately returns Nothing
  rZero <- timeout 0 (pure (99 :: Int))
  print rZero

  -- Generous timeout on fast pure action
  rFast <- timeout 2000000 (pure (sum [1 .. 100 :: Int]))
  print rFast

  -- Short timeout interrupting blocked MVar inside bracket with deterministic cleanup
  cleaned <- newIORef False
  emptyMv <- newEmptyMVar :: IO (MVar Int)
  rBlocked <- timeout 30000 $
    bracket
      (pure ())
      (\() -> writeIORef cleaned True)
      (\() -> takeMVar emptyMv)
  wasCleaned <- readIORef cleaned
  print (rBlocked, wasCleaned)
