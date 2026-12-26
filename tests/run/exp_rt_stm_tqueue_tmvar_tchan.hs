module Main where
import Control.Concurrent (forkIO)
import Control.Concurrent.STM

main :: IO ()
main = do
  -- TQueue FIFO ordering
  q <- newTQueueIO
  atomically $ mapM_ (writeTQueue q) ([1, 2, 3] :: [Int])
  xs <- atomically $ mapM (\_ -> readTQueue q) [1, 2, 3 :: Int]
  print xs

  -- TMVar put/take/tryRead + orElse fallback
  mv1 <- newEmptyTMVarIO
  mv2 <- newTMVarIO (99 :: Int)
  v <- atomically (takeTMVar mv1 `orElse` takeTMVar mv2)
  print v
  emptyCheck <- atomically (isEmptyTMVar mv2)
  print emptyCheck

  -- TChan broadcast with dupTChan across threads
  ch1 <- newTChanIO
  ch2 <- atomically (dupTChan ch1)
  done <- newEmptyTMVarIO
  _ <- forkIO $ do
    atomically $ do
      writeTChan ch1 "hello"
      writeTChan ch1 "world"
    atomically $ putTMVar done ()
  atomically $ takeTMVar done
  a1 <- atomically ((,) <$> readTChan ch1 <*> readTChan ch1)
  a2 <- atomically ((,) <$> readTChan ch2 <*> readTChan ch2)
  print (a1, a2)
