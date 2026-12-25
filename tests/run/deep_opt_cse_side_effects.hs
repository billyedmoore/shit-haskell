module Main where

import Control.Monad.ST (runST)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.STRef (modifySTRef', newSTRef, readSTRef, writeSTRef)

{-# NOINLINE stIndependentRefs #-}
stIndependentRefs :: Int -> (Int, Int, Int)
stIndependentRefs n = runST $ do
  r1 <- newSTRef (0 :: Int)
  r2 <- newSTRef (0 :: Int)
  r3 <- newSTRef (0 :: Int)
  mapM_ (\i -> do
    modifySTRef' r1 (+ i)
    modifySTRef' r2 (+ (i * 2))
    modifySTRef' r3 (\x -> x + i * 3)) [1 .. n]
  writeSTRef r2 777
  a <- readSTRef r1
  b <- readSTRef r2
  c <- readSTRef r3
  pure (a, b, c)

stLoopFreshRefs :: Int -> [Int]
stLoopFreshRefs k = runST $ do
  let go 0 acc = pure (reverse acc)
      go i acc = do
        -- Fresh STRef allocated each iteration with identical initial value 0
        rA <- newSTRef (0 :: Int)
        rB <- newSTRef (0 :: Int)
        modifySTRef' rA (+ i)
        modifySTRef' rB (+ (i * 10))
        a <- readSTRef rA
        b <- readSTRef rB
        go (i - 1) ((a + b) : acc)
  go k []

main :: IO ()
main = do
  -- Distinct IORefs initialized with identical literal 0 must never be CSE-merged
  a <- newIORef (0 :: Int)
  b <- newIORef (0 :: Int)
  c <- newIORef (0 :: Int)
  writeIORef a 10
  writeIORef b 20
  modifyIORef' c (+ 30)
  modifyIORef' a (+ 5)
  va <- readIORef a
  vb <- readIORef b
  vc <- readIORef c
  print (va, vb, vc)
  print (stIndependentRefs 10)
  print (stLoopFreshRefs 6)
