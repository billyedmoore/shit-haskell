{-# LANGUAGE RecursiveDo #-}
module Main where

import Control.Monad.ST (runST)
import Data.STRef (STRef, newSTRef, readSTRef)
import Data.IORef (IORef, newIORef, readIORef)

recMaybe :: Maybe [Int]
recMaybe = mdo
  let xs = 1 : ys
  ys <- Just (2 : xs)
  pure (take 6 xs)

newtype STNode s = STNode (STRef s (Int, STNode s))

runCyclicST :: [Int]
runCyclicST = runST $ do
  rec a <- STNode <$> newSTRef (10 :: Int, b)
      b <- STNode <$> newSTRef (20 :: Int, c)
      c <- STNode <$> newSTRef (30 :: Int, a)
  let next (STNode r) = readSTRef r
  (v1, n2) <- next a
  (v2, n3) <- next n2
  (v3, n1) <- next n3
  (v4, _)  <- next n1
  pure [v1, v2, v3, v4]

newtype IONode = IONode (IORef (Int, IONode))

runCyclicIO :: IO [Int]
runCyclicIO = do
  rec r1 <- IONode <$> newIORef (1 :: Int, r2)
      r2 <- IONode <$> newIORef (2 :: Int, r1)
  let next (IONode r) = readIORef r
  (a, n1) <- next r1
  (b, n2) <- next n1
  (c, _)  <- next n2
  pure [a, b, c]

main :: IO ()
main = do
  print recMaybe
  print runCyclicST
  runCyclicIO >>= print
