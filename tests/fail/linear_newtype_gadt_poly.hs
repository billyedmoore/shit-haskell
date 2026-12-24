{-# LANGUAGE LinearTypes, GADTs #-}
module Main where

newtype U m a where
  U :: a %m -> U m a

main :: IO ()
main = putStrLn "unreachable"
