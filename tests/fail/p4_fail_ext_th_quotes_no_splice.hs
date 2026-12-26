{-# LANGUAGE TemplateHaskellQuotes, NoTemplateHaskell #-}
module Main where
x :: Int
x = $( [| 1 :: Int |] )
main :: IO ()
main = print x
