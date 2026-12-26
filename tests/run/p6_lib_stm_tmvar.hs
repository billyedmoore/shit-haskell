module Main where
import Control.Concurrent
import Control.Concurrent.STM

main :: IO ()
main = do
  tm <- newEmptyTMVarIO :: IO (TMVar Int)
  e0 <- atomically (isEmptyTMVar tm)
  t0 <- atomically (tryTakeTMVar tm)
  p1 <- atomically (tryPutTMVar tm 10)
  p2 <- atomically (tryPutTMVar tm 20)
  r1 <- atomically (readTMVar tm)
  old <- atomically (swapTMVar tm 30)
  v <- atomically (takeTMVar tm)
  print (e0, t0, p1, p2, r1, old, v)
