{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies, FlexibleInstances #-}
module Main where
class MapTo a b | a -> b where
  mapTo :: a -> b
instance MapTo (Maybe a) Int where mapTo _ = 1
instance MapTo (Maybe Int) Bool where mapTo _ = True
main :: IO ()
main = pure ()
