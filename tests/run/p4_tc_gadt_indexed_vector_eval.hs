{-# LANGUAGE GADTs, DataKinds, KindSignatures, TypeOperators, StandaloneDeriving #-}
module Main where

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  VNil  :: Vec 'Z a
  VCons :: a -> Vec n a -> Vec ('S n) a

deriving instance Show a => Show (Vec n a)

vhead :: Vec ('S n) a -> a
vhead (VCons x _) = x

vzipWith :: (a -> b -> c) -> Vec n a -> Vec n b -> Vec n c
vzipWith _ VNil VNil = VNil
vzipWith f (VCons x xs) (VCons y ys) = VCons (f x y) (vzipWith f xs ys)

data SomeVec a where
  SomeVec :: Vec n a -> SomeVec a

vlen :: Vec n a -> Int
vlen VNil = 0
vlen (VCons _ xs) = 1 + vlen xs

main :: IO ()
main = do
  let v1 = VCons (1 :: Int) (VCons 2 (VCons 3 VNil))
      v2 = VCons (10 :: Int) (VCons 20 (VCons 30 VNil))
      v3 = vzipWith (+) v1 v2
  print (vhead v3)
  print v3
  case SomeVec v3 of
    SomeVec v -> print (vlen v)
