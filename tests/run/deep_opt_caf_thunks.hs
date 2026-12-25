{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Monad.ST (runST)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.STRef (modifySTRef', newSTRef, readSTRef)

-- Shared CAFs
cafFibs :: [Integer]
cafFibs = 0 : 1 : zipWith (+) cafFibs (tail cafFibs)

-- Mutually recursive CAFs
cafEvens :: [Int]
cafEvens = 0 : map (+ 1) cafOdds

cafOdds :: [Int]
cafOdds = map (+ 1) cafEvens

-- CAF computed via runST
cafTable :: [Int]
cafTable = runST $ do
  ref <- newSTRef (0 :: Int)
  let go 0 acc = pure (reverse acc)
      go !n acc = do
        modifySTRef' ref (\x -> (x * 7 + n) `mod` 1009)
        v <- readSTRef ref
        go (n - 1) (v : acc)
  go 25 []

-- Derived CAF referencing multiple CAFs
cafSummary :: (Integer, Int, Int)
cafSummary =
  ( cafFibs !! 30
  , sum (take 10 cafEvens) + sum (take 10 cafOdds)
  , sum cafTable
  )

main :: IO ()
main = do
  -- Access shared CAFs multiple times to ensure thunk update doesn't corrupt values
  print (take 12 cafFibs)
  print (cafFibs !! 30, cafFibs !! 35)
  print (take 8 cafEvens, take 8 cafOdds)
  print cafTable
  print cafSummary
  print cafSummary
  -- Initialize IORef from CAF and mutate without affecting CAF
  r <- newIORef (head cafTable)
  modifyIORef' r (+ 1000)
  v <- readIORef r
  print (v, head cafTable)
