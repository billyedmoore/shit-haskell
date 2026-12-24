{-# LANGUAGE Safe #-}
module Main where

import InferredUnsafeRules (f)

main :: IO ()
main = print (f 1)
