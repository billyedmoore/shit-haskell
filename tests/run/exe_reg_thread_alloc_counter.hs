-- Regression test for stg_getThreadAllocationCounterzh / setThreadAllocationCounter#
-- (hledger runtime failure: `unknown primitive stg_getThreadAllocationCounterzh`).
module Main where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import GHC.Conc (disableAllocationLimit, enableAllocationLimit)
import System.Mem (getAllocationCounter, setAllocationCounter)

main :: IO ()
main = do
  c0 <- getAllocationCounter
  print (c0 <= 0)

  setAllocationCounter 100000000
  c1 <- getAllocationCounter
  print (c1 > 0 && c1 <= 100000000)

  enableAllocationLimit
  disableAllocationLimit

  setAllocationCounter (-12345)
  c2 <- getAllocationCounter
  print (c2 <= -12345)

  done <- newEmptyMVar
  _ <- forkIO $ do
    child0 <- getAllocationCounter
    setAllocationCounter 200000000
    child1 <- getAllocationCounter
    putMVar done (child0 <= 0, child1 > 0 && child1 <= 200000000)

  childRes <- takeMVar done
  print childRes

  -- Main thread's counter must remain unaffected by the child thread.
  c3 <- getAllocationCounter
  print (c3 <= -12345)
