{-# LANGUAGE RoleAnnotations #-}
module Main where
import Data.Coerce (coerce)

type role PhantAsRep representational
data PhantAsRep a = PhantAsRep Int deriving Show

type role RepAsNom nominal
data RepAsNom a = RepAsNom a deriving Show

newtype Age = Age Int deriving Show

main :: IO ()
main = do
  let p1 :: PhantAsRep Int
      p1 = PhantAsRep 5
      p2 :: PhantAsRep Age
      p2 = coerce p1
  print p2
  print (RepAsNom (Age 10))
