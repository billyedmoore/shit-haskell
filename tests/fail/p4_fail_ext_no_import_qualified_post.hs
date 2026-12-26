{-# LANGUAGE NoImportQualifiedPost #-}
module Main where
import Data.List qualified as L
main :: IO ()
main = print (L.null ([] :: [Int]))
