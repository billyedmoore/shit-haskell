{-# LANGUAGE Safe #-}
module Main where

import InferredUnsafeGnd (N (..))

main :: IO ()
main = print (N 1 == N 1)
