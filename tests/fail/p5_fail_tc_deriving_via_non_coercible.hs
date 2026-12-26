{-# LANGUAGE DerivingVia #-}
module Main where

newtype A = A Int
  deriving (Eq) via Bool

main :: IO ()
main = pure ()
