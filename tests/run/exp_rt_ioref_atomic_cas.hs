module Main where
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (replicateM_)
import Data.IORef (atomicModifyIORef', atomicWriteIORef, newIORef, readIORef)

main :: IO ()
main = do
  ref <- newIORef (0 :: Int)
  dones <- mapM (\delta -> do
    mv <- newEmptyMVar
    _ <- forkIO $ do
      replicateM_ 200 $ atomicModifyIORef' ref (\n -> (n + delta, ()))
      putMVar mv ()
    pure mv) [1, 2, 3, 4]
  mapM_ takeMVar dones
  print =<< readIORef ref
  atomicWriteIORef ref 77
  old <- atomicModifyIORef' ref (\n -> (n + 3, n))
  cur <- readIORef ref
  print (old, cur)
