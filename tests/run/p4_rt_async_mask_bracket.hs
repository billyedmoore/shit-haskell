module Main where

import Control.Concurrent
import Control.Exception
import Data.IORef

data PingEx = PingEx deriving (Eq, Show)
instance Exception PingEx

main :: IO ()
main = do
  s0 <- getMaskingState
  (s1, s2, s3) <- mask $ \restore -> do
    a <- getMaskingState
    b <- restore getMaskingState
    c <- uninterruptibleMask_ getMaskingState
    pure (a, b, c)

  -- Bracket cleanup on exception
  logRef <- newIORef ([] :: [String])
  let push s = modifyIORef' logRef (++ [s])
  e1 <- try $ bracket
    (push "acq" >> pure ())
    (\_ -> push "rel")
    (\_ -> push "body" >> throwIO PingEx) :: IO (Either PingEx ())
  lg <- readIORef logRef

  -- Async throwTo delivered when thread unmasks/blocks
  ready <- newEmptyMVar
  caught <- newEmptyMVar
  tid <- forkIO $ do
    r <- try $ mask $ \restore -> do
      putMVar ready ()
      restore (takeMVar =<< newEmptyMVar)
    putMVar caught (r :: Either PingEx ())
  takeMVar ready
  throwTo tid PingEx
  cRes <- takeMVar caught

  print (s0, s1, s2, s3, e1, lg, cRes)
