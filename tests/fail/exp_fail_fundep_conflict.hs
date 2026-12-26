{-# LANGUAGE FunctionalDependencies, MultiParamTypeClasses #-}
module Main where

class Rel a b | a -> b where
  rel :: a -> b

instance Rel Int Bool where
  rel _ = True

instance Rel Int Char where
  rel _ = 'x'

main :: IO ()
main = print (rel (1 :: Int) :: Bool)
