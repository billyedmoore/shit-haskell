{-# LANGUAGE TemplateHaskell #-}
module Main where
import THHelper

main :: IO ()
main = print $(reifySummary ''ReifyTarget)
