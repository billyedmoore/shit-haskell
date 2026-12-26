module Main where

import Control.Concurrent
import Control.Concurrent.Chan
import Control.Concurrent.QSem
import Control.Concurrent.QSemN
import Control.Monad (replicateM, replicateM_, forM_)

-- Covers MVar (modify/swap/tryPut/tryTake/read/with), Chan (dupChan,
-- writeList2Chan), QSem, QSemN, forkIO, forkFinally, and myThreadId.

main :: IO ()
main = do
  -- 1. MVar operations
  mv <- newEmptyMVar :: IO (MVar Int)
  print =<< tryTakeMVar mv
  print =<< tryPutMVar mv 10
  print =<< tryPutMVar mv 20
  print =<< readMVar mv
  old <- swapMVar mv 30
  res <- modifyMVar mv (\x -> pure (x + 12, x * 2))
  cur <- withMVar mv pure
  print (old, res, cur)

  -- 2. Chan + dupChan + writeList2Chan
  ch <- newChan :: IO (Chan Int)
  ch2 <- dupChan ch
  writeList2Chan ch [1, 2, 3, 4]
  xs1 <- replicateM 4 (readChan ch)
  xs2 <- replicateM 4 (readChan ch2)
  print (xs1, xs2)

  -- 3. QSem & QSemN deterministic multi-thread rendezvous
  sem <- newQSem 1
  semN <- newQSemN 0
  acc <- newMVar (0 :: Int)
  done <- newEmptyMVar
  tidMain <- myThreadId
  tidChild <- forkFinally (do
    forM_ [1..5] $ \k -> do
      waitQSem sem
      modifyMVar_ acc (\s -> pure (s + k))
      signalQSem sem
    signalQSemN semN 3) (\r -> putMVar done (case r of Right () -> "ok"; Left _ -> "err"))
  waitQSemN semN 3
  st <- takeMVar done
  total <- readMVar acc
  print (tidMain /= tidChild, st, total)
