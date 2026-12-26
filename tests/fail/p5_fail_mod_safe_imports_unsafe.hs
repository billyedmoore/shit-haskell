{-# LANGUAGE Safe #-}
module Main (main) where

import P5UnsafeImpl (rawCompute)

main :: IO ()
main = print (rawCompute 13)
