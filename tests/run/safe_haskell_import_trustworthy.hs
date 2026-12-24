{-# LANGUAGE Safe #-}
module Main where

import TrustworthyHelper (safeAnswer)

main :: IO ()
main = print safeAnswer
