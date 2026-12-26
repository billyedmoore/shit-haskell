{-# LANGUAGE Haskell2010, NoPolymorphicComponents #-}
module Main where
data Box = Box (forall a. a -> a)
main :: IO ()
main = pure ()
