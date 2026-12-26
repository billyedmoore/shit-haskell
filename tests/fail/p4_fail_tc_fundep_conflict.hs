{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies #-}
module Main where

class MapTo a b | a -> b where
  mapTo :: a -> b

instance MapTo Int Bool where
  mapTo _ = True

instance MapTo Int Char where
  mapTo _ = 'a'

main :: IO ()
main = pure ()
