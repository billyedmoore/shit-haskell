{-# LANGUAGE Unsafe #-}
module UnsafeCore (rawDouble) where

import System.IO.Unsafe (unsafePerformIO)

rawDouble :: Int -> Int
rawDouble n = unsafePerformIO (pure (n * 2))
