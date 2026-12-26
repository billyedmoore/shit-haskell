module Main where

import Control.Concurrent
import Control.Concurrent.QSem
import Control.Concurrent.QSemN
import Data.IORef

main :: IO ()
main = do
  sem <- newQSem 1
  acc <- newIORef (0 :: Int)
  dones <- sequence $ replicate 4 $ do
    d <- newEmptyMVar
    _ <- forkIO $ do
      waitQSem sem
      v <- readIORef acc
      yield
      writeIORef acc (v + 1)
      signalQSem sem
      putMVar d ()
    pure d
  mapM_ takeMVar dones
  r1 <- readIORef acc

  semN <- newQSemN 3
  doneN <- newEmptyMVar
  _ <- forkIO $ do
    waitQSemN semN 2
    yield
    signalQSemN semN 2
    putMVar doneN ()
  waitQSemN semN 2
  signalQSemN semN 2
  takeMVar doneN
  -- All 3 units should now be available again
  waitQSemN semN 3
  signalQSemN semN 3
  print (r1, True)
