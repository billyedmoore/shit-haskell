module Main where
import Control.Concurrent
import Control.Concurrent.MVar

main :: IO ()
main = do
  mv <- newEmptyMVar :: IO (MVar Int)
  print =<< isEmptyMVar mv
  print =<< tryTakeMVar mv
  print =<< tryReadMVar mv
  print =<< tryPutMVar mv 10
  print =<< tryPutMVar mv 20
  print =<< isEmptyMVar mv
  print =<< readMVar mv
  print =<< swapMVar mv 30
  print =<< withMVar mv (\x -> pure (x + 5))
  res <- modifyMVar mv (\x -> pure (x * 2, x + 1))
  modifyMVar_ mv (\x -> pure (x + 7))
  final <- takeMVar mv
  print (res, final)
