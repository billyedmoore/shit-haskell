module Main where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Exception (ErrorCall (..))

main :: IO ()
main = do
  -- TMVar operations
  tm <- newEmptyTMVarIO :: IO (TMVar Int)
  r0 <- atomically (tryTakeTMVar tm)
  p1 <- atomically (tryPutTMVar tm 10)
  p2 <- atomically (tryPutTMVar tm 20)
  rd <- atomically (readTMVar tm)
  old <- atomically (swapTMVar tm 30)
  fin <- atomically (takeTMVar tm)
  print (r0, p1, p2, rd, old, fin)

  -- TQueue operations
  tq <- newTQueueIO :: IO (TQueue String)
  atomically $ do
    writeTQueue tq "a"
    writeTQueue tq "b"
    unGetTQueue tq "front"
  pk <- atomically (peekTQueue tq)
  f1 <- atomically (readTQueue tq)
  rest <- atomically (flushTQueue tq)
  print (pk, f1, rest)

  -- TBQueue bounded capacity + retry + orElse
  bq <- newTBQueueIO 2 :: IO (TBQueue Int)
  st0 <- atomically ((,,) (capacityTBQueue bq) <$> isEmptyTBQueue bq <*> isFullTBQueue bq)
  atomically (writeTBQueue bq 1 >> writeTBQueue bq 2)
  st1 <- atomically ((,,) <$> lengthTBQueue bq <*> isEmptyTBQueue bq <*> isFullTBQueue bq)
  blockedRes <- atomically ((writeTBQueue bq 3 >> pure "wrote") `orElse` pure "full-fallback")
  firstOut <- atomically (readTBQueue bq)
  atomically (writeTBQueue bq 3)
  remOut <- atomically (flushTBQueue bq)
  print (st0, st1, blockedRes, firstOut, remOut)

  -- catchSTM atomic rollback
  tvA <- newTVarIO (100 :: Int)
  tvB <- newTVarIO (200 :: Int)
  msg <- atomically $
    (do
      writeTVar tvA 999
      writeTVar tvB 888
      throwSTM (ErrorCall "abort-tx")
      pure "never"
    ) `catchSTM` \(ErrorCall e) -> do
      modifyTVar' tvB (+ 1)
      pure ("recovered:" ++ e)
  vals <- atomically ((,) <$> readTVar tvA <*> readTVar tvB)
  print (msg, vals)

  -- Deterministic cross-thread STM handoff (retry unblocks when peer writes)
  req <- newEmptyTMVarIO :: IO (TMVar Int)
  rsp <- newEmptyTMVarIO :: IO (TMVar Int)
  _ <- forkIO $ do
    x <- atomically (takeTMVar req)
    atomically (putTMVar rsp (x * 7))
  atomically (putTMVar req 6)
  ans <- atomically (takeTMVar rsp)
  print ans
