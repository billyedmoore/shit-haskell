{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies #-}
module Main where
class C a b | a -> b where f :: a -> b
instance C Int Bool where f _ = True
instance C Int Char where f _ = 'a'
main :: IO ()
main = pure ()
