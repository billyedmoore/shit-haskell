module Main where
import Control.Concurrent
import Control.Concurrent.Chan
import Control.Concurrent.QSem

main :: IO ()
main = do
  mv <- newMVar (0 :: Int)
  r1 <- modifyMVar mv (\x -> pure (x + 10, x))
  r2 <- withMVar mv (\x -> pure (x * 3))
  t1 <- tryPutMVar mv 99
  t2 <- tryTakeMVar mv
  t3 <- tryTakeMVar mv
  print (r1, r2, t1, t2, t3)

  ch <- newChan
  writeList2Chan ch [1, 2, 3 :: Int]
  a <- readChan ch
  b <- readChan ch
  c <- readChan ch
  print (a, b, c)

  sem <- newQSem 2
  waitQSem sem
  waitQSem sem
  done <- newEmptyMVar
  _ <- forkIO (waitQSem sem >> putMVar done "acquired")
  signalQSem sem
  putStrLn =<< takeMVar done
  signalQSem sem
  signalQSem sem
