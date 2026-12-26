{-# LANGUAGE RoleAnnotations #-}
module Main where
import Data.Coerce
type role Nom nominal
data Nom a = Nom a
newtype Age = Age Int
bad :: Nom Int -> Nom Age
bad = coerce
main :: IO ()
main = pure ()
