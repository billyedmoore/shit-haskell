{-# LANGUAGE GeneralizedNewtypeDeriving, DerivingStrategies, TypeFamilies #-}
module Main where
type family F a
type instance F Int = Bool
class C a where meth :: F a -> a
instance C Int where meth _ = 1
newtype N = N Int deriving newtype (C)
main :: IO ()
main = pure ()
