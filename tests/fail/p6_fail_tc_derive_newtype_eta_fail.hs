{-# LANGUAGE GeneralizedNewtypeDeriving, DerivingStrategies #-}
module Main where
class C f where meth :: f Int -> Int
newtype Pair a = Pair (a, a)
instance C Pair where meth (Pair (x, y)) = x + y
newtype W a = W (Pair a)
newtype Bad a = Bad (a, a) deriving newtype (C)
main :: IO ()
main = pure ()
