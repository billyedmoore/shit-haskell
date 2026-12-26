module Main (main) where

import Control.Concurrent
import Control.Concurrent.Chan
import Control.Concurrent.QSem
import Control.Concurrent.QSemN
import Control.Monad (forM_, replicateM)
import Data.List (sort)

main :: IO ()
main = do
  -- MVar operations
  mv <- newEmptyMVar
  t0 <- tryTakeMVar mv
  p1 <- tryPutMVar mv (10 :: Int)
  p2 <- tryPutMVar mv 20
  r1 <- readMVar mv
  old <- swapMVar mv 30
  r2 <- withMVar mv (\x -> pure (x + 5))
  r3 <- modifyMVar mv (\x -> pure (x * 2, x + 1))
  r4 <- takeMVar mv
  print (t0, p1, p2, r1, old, r2, r3, r4)

  -- Chan + dupChan
  ch <- newChan
  dup <- dupChan ch
  forM_ [1..5 :: Int] (writeChan ch)
  xs1 <- replicateM 5 (readChan ch)
  xs2 <- replicateM 5 (readChan dup)
  print (xs1, xs2)

  -- QSem bounded concurrency across 8 workers
  sem <- newQSem 3
  resCh <- newChan
  forM_ [1..8 :: Int] $ \i -> forkIO $ do
    waitQSem sem
    let v = i * i
    yield
    writeChan resCh v
    signalQSem sem
  vals <- replicateM 8 (readChan resCh)
  print (sort vals)

  -- QSemN weighted semaphore
  semN <- newQSemN 5
  resN <- newChan
  forM_ [1..5 :: Int] $ \w -> forkIO $ do
    waitQSemN semN w
    yield
    writeChan resN (w * 10)
    signalQSemN semN w
  valsN <- replicateM 5 (readChan resN)
  print (sort valsN)
