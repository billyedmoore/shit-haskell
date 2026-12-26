{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving #-}
module Main where
data NotNT = NotNT Int deriving newtype Eq
main :: IO ()
main = pure ()
