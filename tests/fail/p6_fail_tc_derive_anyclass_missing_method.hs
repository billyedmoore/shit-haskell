{-# LANGUAGE DeriveAnyClass, DerivingStrategies #-}
module Main where
class NeedMethod a where nm :: a -> Int
data T = T deriving anyclass (NeedMethod)
main :: IO ()
main = pure ()
