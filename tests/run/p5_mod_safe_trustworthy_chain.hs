{-# LANGUAGE Safe #-}
module Main (main) where

import P5TrustworthyBridge (safeCompute)

main :: IO ()
main = print (safeCompute 13)
