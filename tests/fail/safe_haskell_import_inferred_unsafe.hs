{-# LANGUAGE Safe #-}
module Main where

import InferredUnsafeImport (sneaky)

main :: IO ()
main = print sneaky
