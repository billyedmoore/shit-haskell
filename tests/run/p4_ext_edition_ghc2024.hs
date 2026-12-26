{-# LANGUAGE GHC2024 #-}
module Main where

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  VNil  :: Vec 'Z a
  VCons :: a -> Vec n a -> Vec ('S n) a

vlen :: Vec n a -> Int
vlen = \case
  VNil -> 0
  VCons _ xs -> 1 + vlen xs

newtype Wrap a = Wrap a
  deriving stock (Show)
  deriving newtype (Eq)

type role Wrap representational

main :: IO ()
main = print (vlen (VCons 'a' (VCons 'b' VNil)), Wrap (1 :: Int) == Wrap 1)
