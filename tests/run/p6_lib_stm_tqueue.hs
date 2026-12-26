module Main where
import Control.Concurrent.STM

main :: IO ()
main = do
  q <- newTQueueIO :: IO (TQueue Int)
  atomically $ do
    writeTQueue q 10
    writeTQueue q 20
    writeTQueue q 30
    unGetTQueue q 5
  p <- atomically (peekTQueue q)
  xs <- atomically (flushTQueue q)
  emp <- atomically (isEmptyTQueue q)
  print (p, xs, emp)
