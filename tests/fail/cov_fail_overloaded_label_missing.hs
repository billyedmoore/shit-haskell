{-# LANGUAGE OverloadedLabels #-}
module Main where
bad :: Int
bad = #noInstance
main :: IO ()
main = print bad
