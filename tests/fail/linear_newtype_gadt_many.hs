{-# LANGUAGE LinearTypes, GADTs #-}
module Main where

newtype U a where
  U :: a -> U a

main :: IO ()
main = putStrLn "unreachable"
