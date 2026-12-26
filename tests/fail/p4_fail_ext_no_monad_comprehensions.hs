{-# LANGUAGE NoMonadComprehensions #-}
module Main where
m :: Maybe Int
m = [x | x <- Just 1]
main :: IO ()
main = print m
