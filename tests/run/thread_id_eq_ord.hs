import Control.Concurrent

main :: IO ()
main = do
  t1 <- myThreadId
  t1b <- myThreadId
  mv <- newEmptyMVar
  t2 <- forkIO $ do
    self <- myThreadId
    putMVar mv self
  t2b <- takeMVar mv
  print (t1 == t1b, t1 /= t1b)
  print (t1 == t2, t1 /= t2)
  print (t2 == t2b, t2 /= t2b)
  print (compare t1 t1b == EQ, compare t2 t2b == EQ)
  print (compare t1 t2 /= EQ, (t1 < t2) /= (t2 < t1))
