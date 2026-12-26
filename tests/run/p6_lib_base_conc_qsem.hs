module Main where
import Control.Concurrent
import Control.Concurrent.QSem
import Control.Concurrent.QSemN
import Control.Monad (replicateM_)
import Data.IORef

main :: IO ()
main = do
  qs <- newQSem 2
  waitQSem qs
  waitQSem qs
  done <- newEmptyMVar
  _ <- forkIO $ do
    waitQSem qs
    putMVar done "acquired-1"
    signalQSem qs
  threadDelay 10000
  signalQSem qs
  putStrLn =<< takeMVar done
  signalQSem qs
  -- QSemN
  qn <- newQSemN 5
  waitQSemN qn 3
  ref <- newIORef (0 :: Int)
  done2 <- newEmptyMVar
  _ <- forkIO $ do
    waitQSemN qn 4
    writeIORef ref 42
    putMVar done2 ()
    signalQSemN qn 4
  threadDelay 10000
  signalQSemN qn 2
  takeMVar done2
  print =<< readIORef ref
