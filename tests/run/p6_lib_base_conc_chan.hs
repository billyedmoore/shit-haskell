module Main where
import Control.Concurrent.Chan
import Control.Monad (replicateM)

main :: IO ()
main = do
  c1 <- newChan :: IO (Chan Int)
  c2 <- dupChan c1
  writeChan c1 10
  writeList2Chan c1 [20, 30, 40]
  xs1 <- replicateM 4 (readChan c1)
  xs2 <- replicateM 4 (readChan c2)
  print (xs1, xs2)
