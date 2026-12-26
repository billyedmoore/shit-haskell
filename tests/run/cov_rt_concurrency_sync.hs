module Main where

import Control.Concurrent
import Control.Monad (forM_, replicateM)
import Data.IORef

main :: IO ()
main = do
  -- MVar full API
  mv <- newEmptyMVar :: IO (MVar Int)
  e0 <- isEmptyMVar mv
  t0 <- tryTakeMVar mv
  p1 <- tryPutMVar mv 10
  p2 <- tryPutMVar mv 20
  r1 <- readMVar mv
  sw <- swapMVar mv 30
  mm <- modifyMVar mv (\x -> pure (x + 5, x * 2))
  r2 <- withMVar mv (\x -> pure (x + 1))
  t1 <- takeMVar mv
  print (e0, t0, p1, p2, r1, sw, mm, r2, t1)
  -- Chan + dupChan + writeList2Chan
  ch <- newChan :: IO (Chan Int)
  ch2 <- dupChan ch
  writeList2Chan ch [1, 2, 3, 4]
  xs1 <- replicateM 4 (readChan ch)
  xs2 <- replicateM 4 (readChan ch2)
  print (xs1, xs2)
  -- Concurrent atomicModifyIORef' contention sum verification
  ref <- newIORef (0 :: Int)
  dones <- replicateM 8 newEmptyMVar
  forM_ (zip [1..8 :: Int] dones) $ \(tid, d) -> forkIO $ do
    forM_ [1..200 :: Int] $ \k ->
      atomicModifyIORef' ref (\acc -> (acc + tid + k, ()))
    putMVar d ()
  mapM_ takeMVar dones
  readIORef ref >>= print
