import Control.Concurrent
import Control.Exception
import System.Mem (performGC)

-- Regression test for deadlock resurrection: when a child thread blocks on an
-- unreachable MVar while its parent waits on the child's result MVar (the
-- `async` withAsync/waitCatch pattern), resurrecting all blocked threads at
-- once would kill the parent with uncaught BlockedIndefinitelyOnMVar even
-- though the child catches it and unblocks the parent.
--
-- A short-lived helper thread keeps `done` reachable during `performGC` (so
-- GHC's GC-driven deadlock detector wakes only the child) and then exits (so
-- hsc's all-blocked deadlock detector runs and must also wake only the child).
main :: IO ()
main = do
  done <- newEmptyMVar :: IO (MVar (Either BlockedIndefinitelyOnMVar Int))
  _ <- forkIO $ do
    dead <- newEmptyMVar :: IO (MVar Int)
    r <- try (takeMVar dead)
    putMVar done r
  _ <- forkIO $ do
    threadDelay 50000
    performGC
    threadDelay 50000
    _ <- tryReadMVar done
    pure ()
  r1 <- takeMVar done
  print r1
