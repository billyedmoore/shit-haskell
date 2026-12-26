{-# LANGUAGE NoMonomorphismRestriction #-}
module Main where

inc = (+ 1)

main :: IO ()
main = print (inc (41 :: Int), inc (1.5 :: Double))
