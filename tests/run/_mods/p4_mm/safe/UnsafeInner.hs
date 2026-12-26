{-# LANGUAGE Unsafe #-}
module UnsafeInner (unsafeVal) where

import System.IO.Unsafe (unsafePerformIO)

unsafeVal :: Int
unsafeVal = unsafePerformIO (pure 77)
