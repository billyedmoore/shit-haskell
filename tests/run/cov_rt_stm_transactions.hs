module Main where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception (Exception, throwIO)
import Control.Monad (forM_, replicateM)

data RollbackEx = RollbackEx String deriving (Eq, Show)
instance Exception RollbackEx

main :: IO ()
main = do
  -- TMVar operations
  tmv <- newEmptyTMVarIO :: IO (TMVar Int)
  r1 <- atomically $ do
    a <- tryTakeTMVar tmv
    b <- tryPutTMVar tmv 10
    c <- tryPutTMVar tmv 20
    d <- readTMVar tmv
    e <- swapTMVar tmv 30
    f <- takeTMVar tmv
    pure (a, b, c, d, e, f)
  print r1
  -- TQueue + TBQueue + TChan
  tq <- newTQueueIO :: IO (TQueue Int)
  qRes <- atomically $ do
    mapM_ (writeTQueue tq) [1, 2, 3]
    unGetTQueue tq 0
    pk <- peekTQueue tq
    allXs <- flushTQueue tq
    pure (pk, allXs)
  print qRes
  tbq <- newTBQueueIO 2 :: IO (TBQueue Int)
  atomically (writeTBQueue tbq 10 >> writeTBQueue tbq 20)
  full <- atomically (isFullTBQueue tbq)
  done <- newEmptyMVar
  _ <- forkIO (atomically (writeTBQueue tbq 30) >> putMVar done ())
  v1 <- atomically (readTBQueue tbq)
  takeMVar done
  rest <- atomically (replicateM 2 (readTBQueue tbq))
  print (full, v1, rest)
  -- TChan dupTChan / cloneTChan
  tc <- newTChanIO :: IO (TChan String)
  atomically (writeTChan tc "a" >> writeTChan tc "b")
  tcDup <- atomically (dupTChan tc)
  tcClone <- atomically (cloneTChan tc)
  atomically (writeTChan tc "c")
  print =<< atomically ((,) <$> replicateM 3 (readTChan tcClone) <*> readTChan tcDup)
  -- Nested orElse + retry rollback + throwSTM/catchSTM rollback
  tv <- newTVarIO (100 :: Int)
  orRes <- atomically $
    (do writeTVar tv 999
        retry)
    `orElse`
    (do cur <- readTVar tv
        writeTVar tv (cur + 5)
        pure cur)
  afterOr <- readTVarIO tv
  print (orRes, afterOr)
  catchRes <- atomically $
    (do writeTVar tv 777
        throwSTM (RollbackEx "abort"))
    `catchSTM`
    (\(RollbackEx m) -> do
        cur <- readTVar tv
        pure (m, cur))
  afterCatch <- readTVarIO tv
  print (catchRes, afterCatch)
