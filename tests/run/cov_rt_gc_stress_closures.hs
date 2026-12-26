{-# LANGUAGE BangPatterns #-}
module Main where

import Data.IORef
import Foreign.StablePtr
import System.Mem (performGC)

data Tree = Tip !Int | Bin Tree !Int Tree

buildTree :: Int -> Int -> Tree
buildTree 0 !x = Tip x
buildTree d !x = Bin (buildTree (d - 1) (x * 2 + 1)) x (buildTree (d - 1) (x * 2 + 2))

sumTree :: Tree -> Int
sumTree (Tip x) = x
sumTree (Bin l x r) = sumTree l + x + sumTree r

-- Build a chain of closures/PAPs that must survive multiple major GCs
mkChain :: Int -> [Int -> Int]
mkChain n = [(\a b c -> a + b * 2 + c) i (i * 3) | i <- [1..n]]

main :: IO ()
main = do
  -- Long-lived old-gen structures + IORef remembered-set mutations
  let closures = mkChain 200
      lazyThunk = sum [x * x | x <- [1..500 :: Int]]
  ref <- newIORef (Tip 0)
  sp <- newStablePtr ("gc-survivor", [1..50 :: Int])
  performGC
  -- Repeatedly allocate medium trees, mutate old-gen IORef to point to nursery trees, and GC
  let loop 0 !acc = pure acc
      loop k !acc = do
        let !t = buildTree 9 k
        writeIORef ref t
        if k `mod` 4 == 0 then performGC else pure ()
        let !s = sumTree t
        loop (k - 1) (acc + (s `mod` 100003))
  total <- loop (24 :: Int) 0
  performGC
  finalTree <- readIORef ref
  (spTag, spList) <- deRefStablePtr sp
  freeStablePtr sp
  let papSum = sum (zipWith ($) closures [1..200])
  print (total, sumTree finalTree, papSum, lazyThunk, spTag, sum spList)
