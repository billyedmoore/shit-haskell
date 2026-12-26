module Main where
import Control.Concurrent.STM

main :: IO ()
main = do
  tv <- newTVarIO (10 :: Int)
  v1 <- atomically $ do
    modifyTVar tv (+ 5)
    modifyTVar' tv (* 2)
    old <- swapTVar tv 99
    cur <- readTVar tv
    pure (old, cur)
  v2 <- readTVarIO tv
  print (v1, v2)
