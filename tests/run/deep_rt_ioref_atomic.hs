module Main where

import Control.Monad.ST (runST)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.STRef (modifySTRef', newSTRef, readSTRef, writeSTRef)

nestedST :: Int -> (Int, [Int])
nestedST base = runST $ do
  outer <- newSTRef base
  results <- mapM (\k -> do
    let innerVal = runST $ do
          inner <- newSTRef (k * 2)
          modifySTRef' inner (+ 1)
          readSTRef inner
    modifySTRef' outer (+ innerVal)
    readSTRef outer) [1 .. 5]
  final <- readSTRef outer
  pure (final, results)

main :: IO ()
main = do
  ref <- newIORef (10 :: Int)
  prev1 <- atomicModifyIORef' ref (\x -> (x + 5, x))
  prev2 <- atomicModifyIORef' ref (\x -> (x * 3, x + 1))
  modifyIORef' ref (\x -> x - 7)
  v1 <- readIORef ref
  print (prev1, prev2, v1)

  -- Lazy writeIORef with bottom replaced before forcing
  box <- newIORef (error "never-forced" :: Int)
  writeIORef box 42
  v2 <- readIORef box
  print v2

  -- Nested runST scopes with independent STRefs
  print (nestedST 100)
  print (nestedST (-5))
