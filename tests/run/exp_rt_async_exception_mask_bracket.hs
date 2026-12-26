module Main where
import Control.Concurrent
import Control.Exception
import Data.IORef

main :: IO ()
main = do
  logRef <- newIORef ([] :: [String])
  let push s = modifyIORef' logRef (++ [s])
  ready <- newEmptyMVar
  done  <- newEmptyMVar
  tid <- forkIO $ do
    (mask $ \restore -> do
      push "acquired"
      putMVar ready ()
      threadDelay 20000
      push "still-masked"
      restore (threadDelay 500000) `onException` push "cleanup"
      ) `catch` (\(_ :: AsyncException) -> push "caught-async")
    putMVar done ()
  takeMVar ready
  throwTo tid ThreadKilled
  takeMVar done
  print =<< readIORef logRef
