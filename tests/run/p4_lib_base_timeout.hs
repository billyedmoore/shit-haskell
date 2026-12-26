module Main where

import Control.Concurrent
import System.Timeout

main :: IO ()
main = do
  r1 <- timeout 1000000 (pure (42 :: Int))
  r2 <- timeout (-1) (pure (99 :: Int))
  mv <- newEmptyMVar :: IO (MVar Int)
  r3 <- timeout 20000 (takeMVar mv)
  print (r1, r2, r3)
