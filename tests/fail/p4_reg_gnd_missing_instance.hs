{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving #-}
module Main where

class Tag a where
  tagOf :: a -> Int
  tagOf _ = 7

newtype W = W Int
  deriving newtype (Tag)

main :: IO ()
main = print (tagOf (W 1))
