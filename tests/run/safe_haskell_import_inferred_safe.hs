{-# LANGUAGE Safe #-}
module Main where

import InferredSafeHelper (doubleSum)

main :: IO ()
main = print (doubleSum [1, 2, 3, 4])
