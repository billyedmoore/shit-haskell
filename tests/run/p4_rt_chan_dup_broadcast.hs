module Main where

import Control.Concurrent
import Control.Concurrent.Chan

main :: IO ()
main = do
  c1 <- newChan :: IO (Chan Int)
  c2 <- dupChan c1
  writeList2Chan c1 [10, 20, 30]
  writeChan c1 40
  a <- sequence (replicate 4 (readChan c1))
  b <- take 4 <$> getChanContents c2
  print (a, b, a == b)
