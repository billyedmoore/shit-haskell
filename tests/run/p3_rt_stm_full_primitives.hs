{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Exception (ErrorCall(..))
import Control.Monad (replicateM)

-- Covers TVar, TMVar, TChan (dup/clone/unGet), TQueue, TBQueue (bounded
-- blocking + retry), orElse, check, throwSTM, catchSTM, and rollback.

main :: IO ()
main = do
  -- 1. TVar rollback on retry & catchSTM
  tv <- newTVarIO (10 :: Int)
  r1 <- atomically $
    (do writeTVar tv 999
        retry)
    `orElse`
    readTVar tv
  r2 <- atomically $
    (do writeTVar tv 888
        throwSTM (ErrorCall "stm-abort"))
    `catchSTM`
    (\(_ :: ErrorCall) -> do
      v <- readTVar tv
      writeTVar tv (v + 5)
      pure v)
  r3 <- readTVarIO tv
  print (r1, r2, r3)

  -- 2. TMVar operations
  tmv <- newEmptyTMVarIO :: IO (TMVar String)
  m0 <- atomically (tryReadTMVar tmv)
  atomically (putTMVar tmv "alpha")
  old <- atomically (swapTMVar tmv "beta")
  cur <- atomically (takeTMVar tmv)
  print (m0, old, cur)

  -- 3. TChan: dupTChan, cloneTChan, unGetTChan
  tc <- newTChanIO :: IO (TChan Int)
  atomically $ do
    writeTChan tc 1
    writeTChan tc 2
  tcClone <- atomically (cloneTChan tc)
  tcDup   <- atomically (dupTChan tc)
  atomically $ do
    writeTChan tc 3
    unGetTChan tc 0
  xsMain  <- atomically (replicateM 4 (readTChan tc))
  xsClone <- atomically (replicateM 3 (readTChan tcClone))
  xsDup   <- atomically (replicateM 1 (readTChan tcDup))
  print (xsMain, xsClone, xsDup)

  -- 4. TQueue & bounded TBQueue blocking across threads
  tq <- newTQueueIO :: IO (TQueue Int)
  atomically $ mapM_ (writeTQueue tq) [10, 20, 30]
  print =<< atomically (flushTQueue tq)

  tbq <- newTBQueueIO 2 :: IO (TBQueue Int)
  atomically $ do
    writeTBQueue tbq 1
    writeTBQueue tbq 2
  done <- newEmptyTMVarIO
  _ <- forkIO $ do
    -- Blocks until main drains one slot
    atomically (writeTBQueue tbq 3)
    atomically (putTMVar done ())
  a <- atomically (readTBQueue tbq)
  atomically (takeTMVar done)
  b <- atomically (readTBQueue tbq)
  c <- atomically (readTBQueue tbq)
  print (a, b, c)
