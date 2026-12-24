{-# LANGUAGE Haskell2010, Trustworthy #-}
module Main where

import safe System.IO.Unsafe (unsafePerformIO)

main :: IO ()
main = print (unsafePerformIO (pure (42 :: Int)))
