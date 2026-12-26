module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Concurrent.STM.TArray (TArray)
import Control.Concurrent.STM.TSem (newTSem, waitTSem, signalTSem, signalTSemN)
import Data.Array.MArray (newArray, readArray, writeArray, getElems)
import Numeric.Natural (Natural)

main :: IO ()
main = do
  -- TArray transactional mutation + orElse rollback
  arr <- atomically (newArray (0 :: Int, 3) (10 :: Int) :: STM (TArray Int Int))
  atomically $ do
    writeArray arr 1 99
    writeArray arr 2 88
  e1 <- atomically (getElems arr)
  -- Attempt a transaction that mutates arr then retries -> orElse rolls back arr!
  rolled <- atomically $
    (do writeArray arr 0 777
        retry
        pure "branch1")
    `orElse`
    (do v0 <- readArray arr 0
        writeArray arr 3 (v0 + 5)
        pure "branch2")
  e2 <- atomically (getElems arr)
  print (e1, rolled, e2)

  -- TSem coordination across threads
  sem <- atomically (newTSem 0)
  out <- newEmptyTMVarIO
  _ <- forkIO $ do
    atomically $ do
      waitTSem sem
      waitTSem sem
      putTMVar out ("acquired-2" :: String)
  atomically (signalTSemN 2 sem)
  res <- atomically (takeTMVar out)
  -- Also test signalTSem
  atomically (signalTSem sem >> waitTSem sem)
  print res

  -- TBQueue bounded operations + flush + unGet
  q <- newTBQueueIO (3 :: Natural)
  atomically $ do
    writeTBQueue q (1 :: Int)
    writeTBQueue q 2
    writeTBQueue q 3
  full <- atomically (isFullTBQueue q)
  h <- atomically (readTBQueue q)
  atomically (unGetTBQueue q 99)
  rest <- atomically (flushTBQueue q)
  print (full, h, rest)

  -- TMVar tryTake / swap
  tmv <- newTMVarIO ("a" :: String)
  old <- atomically (swapTMVar tmv "b")
  got <- atomically (tryTakeTMVar tmv)
  emp <- atomically (tryTakeTMVar tmv)
  print (old, got, emp)
