module Main where
import Control.Concurrent.STM
import Control.Monad (replicateM)

main :: IO ()
main = do
  ch <- newBroadcastTChanIO :: IO (TChan Int)
  r1 <- atomically (dupTChan ch)
  r2 <- atomically (cloneTChan r1)
  atomically $ do
    writeTChan ch 1
    writeTChan ch 2
    unGetTChan r1 0
  xs1 <- atomically (replicateM 3 (readTChan r1))
  xs2 <- atomically (replicateM 2 (readTChan r2))
  emp <- atomically (isEmptyTChan r2)
  print (xs1, xs2, emp)
