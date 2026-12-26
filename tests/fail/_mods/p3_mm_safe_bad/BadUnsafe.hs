{-# LANGUAGE Unsafe #-}
module BadUnsafe where

import System.IO.Unsafe (unsafePerformIO)

boom :: Int
boom = unsafePerformIO (pure 1)
