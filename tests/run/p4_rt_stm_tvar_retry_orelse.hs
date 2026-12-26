module Main where

import Control.Concurrent
import Control.Concurrent.STM

main :: IO ()
main = do
  -- Speculative write inside first branch of orElse must roll back on retry
  tv1 <- newTVarIO (10 :: Int)
  tv2 <- newTVarIO (20 :: Int)
  res1 <- atomically $
    (do writeTVar tv1 999
        retry)
    `orElse`
    (do a <- readTVar tv1
        b <- readTVar tv2
        writeTVar tv2 (a + b)
        pure (a, b))
  v1 <- readTVarIO tv1
  v2 <- readTVarIO tv2

  -- Cross-thread retry wake-up on TVar write
  gate <- newTVarIO (0 :: Int)
  done <- newEmptyMVar
  _ <- forkIO $ do
    x <- atomically $ do
      g <- readTVar gate
      check (g >= 5)
      pure (g * 2)
    putMVar done x
  atomically (writeTVar gate 2)
  yield
  atomically (writeTVar gate 7)
  woken <- takeMVar done

  print (res1, v1, v2, woken)
