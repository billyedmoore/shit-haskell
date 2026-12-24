{-# LANGUAGE Haskell2010 #-}
module InferredUnsafeImport (sneaky) where

import System.IO.Unsafe (unsafePerformIO)

sneaky :: Int
sneaky = unsafePerformIO (pure 7)
