{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies, FlexibleInstances #-}
module Main where
class C a b | a -> b where f :: a -> b
instance C Int (Maybe b) where f _ = Nothing
main :: IO ()
main = pure ()
