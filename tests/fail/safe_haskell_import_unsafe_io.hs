{-# LANGUAGE Safe #-}
module Main where

import System.IO.Unsafe (unsafePerformIO)

main :: IO ()
main = print (unsafePerformIO (pure (42 :: Int)))
