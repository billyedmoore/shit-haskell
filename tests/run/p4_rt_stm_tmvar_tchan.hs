module Main where

import Control.Concurrent.STM

main :: IO ()
main = do
  tmv <- newEmptyTMVarIO :: IO (TMVar Int)
  tmRes <- atomically $ do
    a <- tryTakeTMVar tmv
    b <- tryPutTMVar tmv 11
    c <- tryPutTMVar tmv 22
    d <- swapTMVar tmv 33
    e <- readTMVar tmv
    f <- takeTMVar tmv
    pure (a, b, c, d, e, f)

  tc <- newTChanIO :: IO (TChan Int)
  tcRes <- atomically $ do
    writeTChan tc 1
    writeTChan tc 2
    tcClone <- cloneTChan tc
    tcDup <- dupTChan tc
    writeTChan tc 3
    unGetTChan tc 0
    xs <- sequence (replicate 4 (readTChan tc))
    ys <- sequence (replicate 3 (readTChan tcClone))
    z  <- readTChan tcDup
    pure (xs, ys, z)

  print (tmRes, tcRes)
