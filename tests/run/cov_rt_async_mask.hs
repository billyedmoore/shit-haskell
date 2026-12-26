{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Control.Concurrent
import Control.Exception
import Data.IORef

data PingEx = PingEx String deriving (Eq, Show)
instance Exception PingEx

main :: IO ()
main = do
  -- Masking state transitions
  s0 <- getMaskingState
  s1 <- mask $ \restore -> do
    m1 <- getMaskingState
    m2 <- restore getMaskingState
    m3 <- uninterruptibleMask $ \_ -> getMaskingState
    pure (m1, m2, m3)
  s2 <- getMaskingState
  print (s0, s1, s2)
  -- Deterministic async throwTo delivered to thread waiting on MVar while masked -> restored
  ready <- newEmptyMVar
  gate <- newEmptyMVar
  done <- newEmptyMVar
  logRef <- newIORef ([] :: [String])
  let push s = modifyIORef' logRef (++ [s])
  tid <- forkIO $ do
    r <- try $ mask $ \restore -> do
      push "masked-start"
      putMVar ready ()
      -- Wait synchronously for throwTo to be queued; restore delivers it!
      takeMVar gate
      push "before-restore"
      restore (pure ())
      push "after-restore-should-not-run"
    case r of
      Left (PingEx msg) -> push ("caught:" ++ msg)
      Right () -> push "no-ex"
    putMVar done ()
  takeMVar ready
  -- Fork a thread to send throwTo (blocks until target enters interruptible point / restore)
  throwDone <- newEmptyMVar
  _ <- forkIO (throwTo tid (PingEx "hello-async") >> putMVar throwDone ())
  putMVar gate ()
  takeMVar throwDone
  takeMVar done
  readIORef logRef >>= print
