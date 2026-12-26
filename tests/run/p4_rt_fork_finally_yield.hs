module Main where

import Control.Concurrent
import Data.List (sort)

main :: IO ()
main = do
  results <- newEmptyMVar
  done1 <- newEmptyMVar
  done2 <- newEmptyMVar

  tidMain <- myThreadId
  tid1 <- forkFinally
    (do yield
        t <- myThreadId
        pure (t /= tidMain, 10 :: Int))
    (\res -> putMVar done1 (either (const (False, -1)) id res))

  _ <- forkIO $ do
    yield
    putMVar results (20 :: Int)

  _ <- forkFinally
    (error "boom-worker" :: IO Int)
    (\res -> putMVar done2 (either (const True) (const False) res))

  r1 <- takeMVar done1
  r2 <- takeMVar results
  r3 <- takeMVar done2
  let sameCheck = tid1 /= tidMain
  print (sameCheck, r1, r2, r3, sort [3, 1, 2 :: Int])
