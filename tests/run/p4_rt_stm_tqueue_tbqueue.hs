module Main where

import Control.Concurrent
import Control.Concurrent.STM

main :: IO ()
main = do
  tq <- newTQueueIO :: IO (TQueue Int)
  tqRes <- atomically $ do
    mapM_ (writeTQueue tq) [10, 20, 30]
    p <- peekTQueue tq
    unGetTQueue tq 5
    allItems <- flushTQueue tq
    e <- isEmptyTQueue tq
    pure (p, allItems, e)

  tbq <- newTBQueueIO 2 :: IO (TBQueue Int)
  atomically $ do
    writeTBQueue tbq 1
    writeTBQueue tbq 2
  (fullBefore, lenBefore) <- atomically $ (,) <$> isFullTBQueue tbq <*> lengthTBQueue tbq

  done <- newEmptyMVar
  _ <- forkIO $ do
    atomically (writeTBQueue tbq 3)
    putMVar done ()
  x1 <- atomically (readTBQueue tbq)
  takeMVar done
  rest <- atomically (flushTBQueue tbq)

  print (tqRes, fullBefore, lenBefore, x1, rest)
