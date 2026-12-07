{-# LANGUAGE DerivingStrategies #-}

module Main where

class MyClass a

data D = D deriving stock MyClass

main :: IO ()
main = pure ()
