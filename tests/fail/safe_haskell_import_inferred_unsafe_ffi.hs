{-# LANGUAGE Safe #-}
module Main where

import InferredUnsafeFfi (c_sin)

main :: IO ()
main = print (c_sin 0)
