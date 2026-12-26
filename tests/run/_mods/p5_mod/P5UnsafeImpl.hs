{-# LANGUAGE Unsafe #-}
module P5UnsafeImpl (rawCompute) where

import System.IO.Unsafe (unsafePerformIO)

rawCompute :: Int -> Int
rawCompute n = unsafePerformIO (pure (n * 3 + 1))
