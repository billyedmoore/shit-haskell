{-# LANGUAGE Trustworthy #-}
module TrustworthyHelper (safeAnswer) where

import System.IO.Unsafe (unsafePerformIO)

safeAnswer :: Int
safeAnswer = unsafePerformIO (pure 42)
