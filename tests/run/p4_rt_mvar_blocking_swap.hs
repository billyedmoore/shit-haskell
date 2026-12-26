module Main where

import Control.Concurrent

main :: IO ()
main = do
  mv <- newEmptyMVar :: IO (MVar Int)
  t0 <- tryTakeMVar mv
  r0 <- tryReadMVar mv
  p0 <- tryPutMVar mv 10
  p1 <- tryPutMVar mv 20
  r1 <- readMVar mv
  s1 <- swapMVar mv 30
  w1 <- withMVar mv (\x -> pure (x + 5))
  m1 <- modifyMVar mv (\x -> pure (x + 12, x * 2))
  finalVal <- takeMVar mv

  -- Blocking producer-consumer handoff
  ch <- newEmptyMVar
  ack <- newEmptyMVar
  _ <- forkIO $ do
    mapM_ (putMVar ch) [1..5 :: Int]
    putMVar ack ()
  xs <- sequence (replicate 5 (takeMVar ch))
  takeMVar ack
  print (t0, r0, p0, p1, r1, s1, w1, m1, finalVal, xs)
