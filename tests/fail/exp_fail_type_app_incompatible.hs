{-# LANGUAGE TypeApplications #-}
module Main where
bad :: Int
bad = id @Bool (1 :: Int)
main :: IO ()
main = print bad
