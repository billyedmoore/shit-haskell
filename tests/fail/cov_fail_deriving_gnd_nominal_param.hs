{-# LANGUAGE GeneralizedNewtypeDeriving, RoleAnnotations, MultiParamTypeClasses #-}
module Main where
type role Nom nominal
data Nom a = Nom a
class C a where
  mkC :: a -> Nom a
instance C Int where
  mkC = Nom
newtype Age = Age Int deriving newtype C
main :: IO ()
main = pure ()
