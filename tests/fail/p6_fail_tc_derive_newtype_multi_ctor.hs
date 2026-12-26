{-# LANGUAGE GeneralizedNewtypeDeriving, DerivingStrategies #-}
module Main where
data D = D1 Int | D2 Int deriving newtype (Eq)
main :: IO ()
main = pure ()
