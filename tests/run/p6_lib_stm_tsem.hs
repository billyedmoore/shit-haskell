module Main where
import Control.Concurrent
import Control.Concurrent.STM
import Control.Concurrent.STM.TSem

main :: IO ()
main = do
  sem <- atomically (newTSem 2)
  atomically (waitTSem sem >> waitTSem sem)
  got <- newEmptyMVar
  _ <- forkIO $ do
    atomically (waitTSem sem)
    putMVar got "acquired"
    atomically (signalTSem sem)
  threadDelay 10000
  atomically (signalTSem sem)
  putStrLn =<< takeMVar got
