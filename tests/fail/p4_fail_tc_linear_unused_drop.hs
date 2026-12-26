{-# LANGUAGE LinearTypes #-}
module Main where

dropLin :: a %1 -> Int
dropLin _ = 0

main :: IO ()
main = print (dropLin (1 :: Int))
