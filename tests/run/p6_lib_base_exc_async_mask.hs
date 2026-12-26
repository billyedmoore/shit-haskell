module Main where
import Control.Concurrent
import Control.Exception

main :: IO ()
main = do
  print =<< getMaskingState
  mask $ \restore -> do
    print =<< getMaskingState
    restore $ print =<< getMaskingState
  uninterruptibleMask_ $ print =<< getMaskingState
  ready <- newEmptyMVar
  done  <- newEmptyMVar
  tid <- forkIO $ do
    r <- try $ mask $ \restore -> do
      putMVar ready ()
      restore (threadDelay 5000000)
    case r :: Either AsyncException () of
      Left ThreadKilled -> putMVar done "killed"
      Left other        -> putMVar done ("other:" ++ show other)
      Right ()          -> putMVar done "normal"
  takeMVar ready
  threadDelay 10000
  throwTo tid ThreadKilled
  putStrLn =<< takeMVar done
