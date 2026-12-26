{-# LANGUAGE NoPackageImports #-}
module Main where
import "base" Data.List
main :: IO ()
main = print (null ([] :: [Int]))
