module Main where
import Control.Concurrent
import Control.Concurrent.STM

main :: IO ()
main = do
  q <- newTBQueueIO 2 :: IO (TBQueue Int)
  atomically (writeTBQueue q 1 >> writeTBQueue q 2)
  full <- atomically (isFullTBQueue q)
  done <- newEmptyMVar
  _ <- forkIO $ do
    atomically (writeTBQueue q 3)
    putMVar done ()
  threadDelay 10000
  a <- atomically (readTBQueue q)
  takeMVar done
  rest <- atomically (flushTBQueue q)
  print (full, a, rest)
