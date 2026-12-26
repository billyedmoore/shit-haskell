{-# LANGUAGE NoTypeApplications #-}
module Main where
bad :: Int
bad = id @Int 1
main :: IO ()
main = print bad
