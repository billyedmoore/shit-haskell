{-# LANGUAGE NoAllowAmbiguousTypes #-}
module Main where

f :: Show a => String
f = "hi"

main :: IO ()
main = putStrLn f
