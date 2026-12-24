{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.IORef
import GHC.Conc (STM, TVar, atomically, newTVarIO, readTVar, retry, writeTVar)
import System.Mem (performGC)

data Tree = Leaf !Int | Node Tree Tree

mkTree :: Int -> Int -> Tree
mkTree 0 !x = Leaf x
mkTree d !x = Node (mkTree (d - 1) (x * 2)) (mkTree (d - 1) (x * 2 + 1))

sumTree :: Tree -> Int
sumTree (Leaf x)   = x
sumTree (Node l r) = sumTree l + sumTree r

sharedCaf :: [Int]
sharedCaf = [x * x | x <- [1..2000]]
{-# NOINLINE sharedCaf #-}

fib :: Int -> Int
fib 0 = 0
fib 1 = 1
fib n = fib (n - 1) + fib (n - 2)
{-# NOINLINE fib #-}

main :: IO ()
main = do
  -- 1. Parallel CPU work across forkIO + forkOn
  fibMvs <- replicateM 4 newEmptyMVar
  forM_ (zip [0..3 :: Int] fibMvs) $ \(c, mv) ->
    forkOn c (let !r = fib (24 + c - c) in putMVar mv r)
  fibs <- mapM takeMVar fibMvs
  print fibs

  -- 2. Concurrent allocation + STW GC + old-gen writes
  gcMvs <- replicateM 4 newEmptyMVar
  ref <- newIORef (Leaf 0)
  forM_ (zip [1..4 :: Int] gcMvs) $ \(i, mv) -> forkIO $ do
    let go 0 !acc = putMVar mv acc
        go k !acc = do
          let t = mkTree 10 (i + k)
          when (k `mod` 4 == 0) (writeIORef ref t)
          let !s = sumTree t
          go (k - 1) (acc + s)
    go (16 :: Int) 0
  gcRes <- mapM takeMVar gcMvs
  performGC
  print (sum gcRes)

  -- 3. Concurrent shared thunk & CAF forcing + failing thunk unwind
  let sharedThunk = sum [1..50000 :: Int]
  thMvs <- replicateM 8 newEmptyMVar
  forM_ thMvs $ \mv -> forkIO $ do
    let !r = sharedThunk + sum sharedCaf
    putMVar mv r
  thRes <- mapM takeMVar thMvs
  print (all (== head thRes) thRes, head thRes)

  let badThunk :: Int
      badThunk = error "shared-boom"
  badMvs <- replicateM 4 newEmptyMVar
  forM_ badMvs $ \mv -> forkIO $ do
    r <- try (evaluate badThunk) :: IO (Either SomeException Int)
    putMVar mv (either (const True) (const False) r)
  badRes <- mapM takeMVar badMvs
  print (and badRes)

  -- 4. MVar ping-pong + readMVar broadcast
  a <- newEmptyMVar
  b <- newEmptyMVar
  done <- newEmptyMVar
  let rounds = 2000 :: Int
  _ <- forkIO $ do
    replicateM_ rounds $ do
      x <- takeMVar a
      putMVar b (x + 1)
    putMVar done ()
  let ping 0 !v = pure v
      ping k !v = putMVar a v >> takeMVar b >>= ping (k - 1)
  final <- ping rounds (0 :: Int)
  takeMVar done
  print final

  sig <- newEmptyMVar
  rmvs <- replicateM 4 newEmptyMVar
  forM_ rmvs $ \mv -> forkIO (readMVar sig >>= putMVar mv)
  threadDelay 2000
  putMVar sig (77 :: Int)
  print =<< mapM takeMVar rmvs

  -- 5. STM concurrent bank transfers + retry wakeup
  accts <- replicateM 4 (newTVarIO (500 :: Int))
  stmMvs <- replicateM 4 newEmptyMVar
  forM_ (zip [0..3 :: Int] stmMvs) $ \(w, mv) -> forkIO $ do
    forM_ [1..250 :: Int] $ \step -> do
      let fromV = accts !! ((w + step) `mod` 4)
          toV   = accts !! ((w + step * 3 + 1) `mod` 4)
      atomically $ do
        bal <- readTVar fromV
        when (bal >= 1) $ do
          writeTVar fromV (bal - 1)
          b2 <- readTVar toV
          writeTVar toV (b2 + 1)
    putMVar mv ()
  mapM_ takeMVar stmMvs
  print =<< atomically (sum <$> mapM readTVar accts)

  gate <- newTVarIO (0 :: Int)
  gOut <- newEmptyMVar
  _ <- forkIO $ do
    v <- atomically $ do
      x <- readTVar gate
      when (x < 5) retry
      pure x
    putMVar gOut v
  forM_ [1..5 :: Int] $ \k -> atomically (writeTVar gate k) >> yield
  print =<< takeMVar gOut

  -- 6. atomicModifyIORef' concurrent counter
  cnt <- newIORef (0 :: Int)
  cntMvs <- replicateM 4 newEmptyMVar
  forM_ cntMvs $ \mv -> forkIO $ do
    replicateM_ 2500 (atomicModifyIORef' cnt (\x -> (x + 1, ())))
    putMVar mv ()
  mapM_ takeMVar cntMvs
  print =<< readIORef cnt

  -- 7. Async killThread across capabilities with cleanup
  forM_ [1..8 :: Int] $ \i -> do
    started <- newEmptyMVar
    cleaned <- newEmptyMVar
    tid <- forkIO $ bracket_ (putMVar started ()) (putMVar cleaned ()) $ do
      if even i
        then let spin !k = spin (k + 1 :: Int) in evaluate (spin 0) >> pure ()
        else newEmptyMVar >>= \(mv :: MVar ()) -> takeMVar mv
    takeMVar started
    killThread tid
    takeMVar cleaned
  putStrLn "kill-ok"
