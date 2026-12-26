{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies #-}
module Main where
class C a b | a -> c where f :: a -> b
main :: IO ()
main = pure ()
