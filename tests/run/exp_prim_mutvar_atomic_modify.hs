module Main where
import Data.IORef

main :: IO ()
main = do
  ref <- newIORef (10 :: Int)
  old1 <- atomicModifyIORef' ref (\x -> (x + 5, x))
  old2 <- atomicModifyIORef' ref (\x -> (x * 2, x))
  cur  <- readIORef ref
  print (old1, old2, cur)
