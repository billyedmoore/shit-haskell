{-# LANGUAGE Safe #-}
module Main where

-- Illegal: System.IO.Unsafe is not Safe/Trustworthy.
import System.IO.Unsafe (unsafePerformIO)

main :: IO ()
main = print (unsafePerformIO (pure (1 :: Int)))
