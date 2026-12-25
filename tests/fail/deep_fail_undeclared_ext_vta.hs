{-# LANGUAGE Haskell2010, NoTypeApplications #-}
module Main where

bad :: Int
bad = id @Int 5

main :: IO ()
main = print bad
