module Main where

import Control.Concurrent.STM
import Control.Exception (ErrorCall (..))

transfer :: TVar Int -> TVar Int -> Int -> STM ()
transfer from to amt = do
  bal <- readTVar from
  if bal < amt
    then retry
    else do
      writeTVar from (bal - amt)
      modifyTVar' to (+ amt)

main :: IO ()
main = do
  -- Multi-TVar conservation + nested orElse/retry
  a <- newTVarIO (100 :: Int)
  b <- newTVarIO (50 :: Int)
  c <- newTVarIO (25 :: Int)

  res1 <- atomically $
    (transfer b a 80 >> pure "b->a")
      `orElse` (transfer c a 40 >> pure "c->a")
      `orElse` (transfer a c 30 >> pure "a->c")
  s1 <- atomically ((,,) <$> readTVar a <*> readTVar b <*> readTVar c)
  print (res1, s1, (\(x, y, z) -> x + y + z) s1)

  -- Partial rollback with catchSTM inside outer transaction
  outerRes <- atomically $ do
    modifyTVar' a (+ 10)
    inner <-
      (do
        writeTVar b 9999
        writeTVar c 8888
        throwSTM (ErrorCall "inner-fail")
        pure "unreachable"
      ) `catchSTM` \(ErrorCall msg) -> do
        modifyTVar' b (+ 5)
        pure ("caught:" ++ msg)
    pure inner
  s2 <- atomically ((,,) <$> readTVar a <*> readTVar b <*> readTVar c)
  print (outerRes, s2)

  -- TChan with dupTChan and cloneTChan
  ch <- newTChanIO :: IO (TChan String)
  atomically $ do
    writeTChan ch "m1"
    writeTChan ch "m2"
  cl <- atomically (cloneTChan ch)
  dp <- atomically (dupTChan ch)
  atomically (writeTChan ch "m3")
  let drain t = do
        e <- isEmptyTChan t
        if e then pure [] else (:) <$> readTChan t <*> drain t
  rOrig <- atomically (drain ch)
  rClone <- atomically (drain cl)
  rDup <- atomically (drain dp)
  print (rOrig, rClone, rDup)
