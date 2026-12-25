{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies #-}
module Main where

class C a b | a -> b where
  conv :: a -> b

instance C Int Bool where
  conv n = n > 0

instance C Int Char where
  conv _ = 'x'

main :: IO ()
main = print (conv (1 :: Int) :: Bool)
