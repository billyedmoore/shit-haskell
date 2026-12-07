{-# LANGUAGE NoFieldSelectors #-}
module Main where

data R = R { onlyField :: Int }

main :: IO ()
main = print (onlyField (R 1))
