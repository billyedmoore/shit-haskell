{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies, FlexibleInstances #-}
module Main where

class C a b | a -> b where
  mk :: a -> b

-- Violates coverage condition without UndecidableInstances: `b` not determined by `Int`
instance C Int [b] where
  mk _ = []

main :: IO ()
main = pure ()
