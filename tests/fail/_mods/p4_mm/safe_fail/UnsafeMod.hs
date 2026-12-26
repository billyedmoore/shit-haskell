{-# LANGUAGE Unsafe #-}
module UnsafeMod where

import System.IO.Unsafe (unsafePerformIO)

danger :: Int
danger = unsafePerformIO (pure 1)
