{-# LANGUAGE DerivingStrategies #-}
module Main where
class MyClass a where mc :: a -> Int
data T = T deriving stock (MyClass)
main :: IO ()
main = pure ()
