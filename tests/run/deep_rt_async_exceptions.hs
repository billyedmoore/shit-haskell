module Main where

import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception
  ( Exception
  , bracket
  , mask
  , onException
  , throwTo
  , try
  , uninterruptibleMask_
  )
import Data.IORef (modifyIORef', newIORef, readIORef)

data CancelEx = CancelEx String deriving (Eq, Show)
instance Exception CancelEx

main :: IO ()
main = do
  -- 1. bracket + onException cleanup upon async throwTo
  log1 <- newIORef ([] :: [String])
  ready1 <- newEmptyMVar
  never1 <- newEmptyMVar :: IO (MVar ())
  done1 <- newEmptyMVar
  let addLog ref msg = modifyIORef' ref (++ [msg])

  tid1 <- forkIO $ do
    res <- try $
      bracket
        (addLog log1 "acquire")
        (\() -> addLog log1 "release")
        (\() ->
          (do
            putMVar ready1 ()
            takeMVar never1
            addLog log1 "unreachable")
          `onException` addLog log1 "onException")
    addLog log1 ("result:" ++ show (res :: Either CancelEx ()))
    putMVar done1 ()

  takeMVar ready1
  throwTo tid1 (CancelEx "stop-bracket")
  takeMVar done1
  readIORef log1 >>= print

  -- 2. mask + restore delivers async exception inside restore, runs cleanup masked
  log2 <- newIORef ([] :: [String])
  ready2 <- newEmptyMVar
  never2 <- newEmptyMVar :: IO (MVar ())
  done2 <- newEmptyMVar

  tid2 <- forkIO $ do
    mask $ \restore -> do
      addLog log2 "masked-start"
      putMVar ready2 ()
      res <- try (restore (takeMVar never2))
      addLog log2 ("caught-in-mask:" ++ show (res :: Either CancelEx ()))
    putMVar done2 ()

  takeMVar ready2
  throwTo tid2 (CancelEx "stop-mask")
  takeMVar done2
  readIORef log2 >>= print

  -- 3. uninterruptibleMask_ defers delivery across blocking MVar take
  log3 <- newIORef ([] :: [String])
  entered3 <- newEmptyMVar
  gate3 <- newEmptyMVar
  waitKill3 <- newEmptyMVar :: IO (MVar ())
  thrown3 <- newEmptyMVar
  done3 <- newEmptyMVar

  tid3 <- forkIO $ do
    res <- try $ do
      uninterruptibleMask_ $ do
        putMVar entered3 ()
        takeMVar gate3
        addLog log3 "finished-uninterruptible"
      takeMVar waitKill3
    addLog log3 ("after-unint:" ++ show (res :: Either CancelEx ()))
    putMVar done3 ()

  takeMVar entered3
  _ <- forkIO (throwTo tid3 (CancelEx "deferred") >> putMVar thrown3 ())
  threadDelay 15000
  putMVar gate3 ()
  takeMVar thrown3
  takeMVar done3
  readIORef log3 >>= print
