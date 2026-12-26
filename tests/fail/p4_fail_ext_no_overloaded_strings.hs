{-# LANGUAGE NoOverloadedStrings #-}
module Main where
import Data.String
newtype S = S String
instance IsString S where fromString = S
s :: S
s = "hello"
main :: IO ()
main = pure ()
