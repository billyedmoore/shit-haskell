module Main where
import Control.Exception (SomeException, evaluate, try)
import Data.IORef

main :: IO ()
main = do
  r <- newIORef (10 :: Int)
  modifyIORef r (+ 5)
  print =<< readIORef r
  modifyIORef' r (* 2)
  print =<< readIORef r
  old1 <- atomicModifyIORef r (\x -> (x + 7, x))
  cur1 <- readIORef r
  old2 <- atomicModifyIORef' r (\x -> (x * 3, x + 1))
  cur2 <- readIORef r
  atomicWriteIORef r 99
  cur3 <- readIORef r
  print (old1, cur1, old2, cur2, cur3)
  -- Lazy modifyIORef does not force immediately, modifyIORef' does:
  r2 <- newIORef (1 :: Int)
  modifyIORef r2 (\_ -> error "lazy-boom")
  writeIORef r2 77
  print =<< readIORef r2
  res <- try (modifyIORef' r2 (\_ -> error "strict-boom")) :: IO (Either SomeException ())
  print (either (const "CAUGHT") (const "OK") res)
