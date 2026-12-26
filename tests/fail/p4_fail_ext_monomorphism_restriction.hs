{-# LANGUAGE MonomorphismRestriction #-}
module Main where
inc = (+ 1)
main :: IO ()
main = print (inc (1 :: Int), inc (1.5 :: Double))
