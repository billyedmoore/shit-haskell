module Main where

import Control.Concurrent
import Control.Monad (replicateM_)
import Data.IORef

main :: IO ()
main = do
  ref <- newIORef (0 :: Int)
  dones <- sequence $ replicate 6 $ do
    d <- newEmptyMVar
    _ <- forkIO $ do
      replicateM_ 200 $ atomicModifyIORef' ref (\n -> (n + 1, ()))
      putMVar d ()
    pure d
  mapM_ takeMVar dones
  v1 <- readIORef ref
  old <- atomicModifyIORef' ref (\n -> (n * 2, n))
  v2 <- readIORef ref
  atomicWriteIORef ref 999
  v3 <- readIORef ref
  print (v1, old, v2, v3)
