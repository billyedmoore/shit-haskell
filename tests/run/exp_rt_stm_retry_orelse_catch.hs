module Main where
import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception (ErrorCall(..))

main :: IO ()
main = do
  accA <- newTVarIO (100 :: Int)
  accB <- newTVarIO (50 :: Int)

  -- orElse fallback when first branch retries
  res1 <- atomically $
    (do a <- readTVar accA
        check (a >= 500)
        pure "enough")
    `orElse`
    (do writeTVar accA 80
        modifyTVar' accB (+ 20)
        pure "fallback")
  print res1
  print =<< atomically ((,) <$> readTVar accA <*> readTVar accB)

  -- catchSTM rolls back inner writes before handler runs
  res2 <- atomically $
    catchSTM
      (do writeTVar accA 999
          throwSTM (ErrorCall "boom"))
      (\(_ :: ErrorCall) -> readTVar accA)
  print res2

  -- retry wakeup across threads
  gate <- newTVarIO False
  done <- newEmptyMVar
  _ <- forkIO $ do
    v <- atomically $ do
      open <- readTVar gate
      check open
      pure (42 :: Int)
    putMVar done v
  atomically (writeTVar gate True)
  print =<< takeMVar done
