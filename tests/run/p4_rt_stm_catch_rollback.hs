module Main where

import Control.Concurrent.STM
import Control.Exception (Exception)

data TxBoom = TxBoom String deriving (Eq, Show)
instance Exception TxBoom

main :: IO ()
main = do
  outer <- newTVarIO (1 :: Int)
  inner <- newTVarIO (10 :: Int)
  tag <- atomically $ do
    writeTVar outer 2
    catchSTM
      (do writeTVar outer 999
          writeTVar inner 888
          throwSTM (TxBoom "abort"))
      (\(TxBoom m) -> do
          o <- readTVar outer
          i <- readTVar inner
          writeTVar inner (i + 5)
          pure (m, o, i))
  oFinal <- readTVarIO outer
  iFinal <- readTVarIO inner
  print (tag, oFinal, iFinal)
