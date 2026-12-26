{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving #-}
module Main where

data NotNewtype = NotNewtype Int
  deriving newtype (Eq)

main :: IO ()
main = pure ()
