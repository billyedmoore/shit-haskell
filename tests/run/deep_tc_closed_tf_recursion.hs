{-# LANGUAGE DataKinds, GADTs, TypeFamilies, TypeOperators, StandaloneDeriving, ScopedTypeVariables, UndecidableInstances #-}
module Main where

import Data.Type.Equality ((:~:) (..))

data Nat = Z | S Nat

type family Add (m :: Nat) (n :: Nat) :: Nat where
  Add 'Z     n = n
  Add ('S m) n = 'S (Add m n)

type family Mul (m :: Nat) (n :: Nat) :: Nat where
  Mul 'Z     n = 'Z
  Mul ('S m) n = Add n (Mul m n)

data SNat (n :: Nat) where
  SZ :: SNat 'Z
  SS :: SNat n -> SNat ('S n)

data Vec (n :: Nat) a where
  VNil  :: Vec 'Z a
  VCons :: a -> Vec n a -> Vec ('S n) a

deriving instance Show a => Show (Vec n a)
deriving instance Eq a => Eq (Vec n a)

vecLen :: Vec n a -> SNat n
vecLen VNil         = SZ
vecLen (VCons _ xs) = SS (vecLen xs)

vAppend :: Vec m a -> Vec n a -> Vec (Add m n) a
vAppend VNil         ys = ys
vAppend (VCons x xs) ys = VCons x (vAppend xs ys)

vZipWith :: (a -> b -> c) -> Vec n a -> Vec n b -> Vec n c
vZipWith _ VNil         VNil         = VNil
vZipWith f (VCons x xs) (VCons y ys) = VCons (f x y) (vZipWith f xs ys)

vToList :: Vec n a -> [a]
vToList VNil         = []
vToList (VCons x xs) = x : vToList xs

addZeroRight :: SNat n -> Add n 'Z :~: n
addZeroRight SZ     = Refl
addZeroRight (SS n) = case addZeroRight n of Refl -> Refl

addSuccRight :: SNat m -> SNat n -> Add m ('S n) :~: 'S (Add m n)
addSuccRight SZ     _ = Refl
addSuccRight (SS m) n = case addSuccRight m n of Refl -> Refl

vReverse :: forall n a. Vec n a -> Vec n a
vReverse xs =
  case addZeroRight (vecLen xs) of
    Refl -> go SZ (vecLen xs) VNil xs
  where
    go :: SNat acc -> SNat rem -> Vec acc a -> Vec rem a -> Vec (Add rem acc) a
    go _    SZ     acc VNil = acc
    go sacc (SS r) acc (VCons y ys) =
      case addSuccRight r sacc of
        Refl -> go (SS sacc) r (VCons y acc) ys

vReplicate :: SNat n -> a -> Vec n a
vReplicate SZ     _ = VNil
vReplicate (SS n) x = VCons x (vReplicate n x)

vConcat :: Vec m (Vec n a) -> Vec (Mul m n) a
vConcat VNil         = VNil
vConcat (VCons v vs) = vAppend v (vConcat vs)

main :: IO ()
main = do
  let v1 = VCons (1 :: Int) (VCons 2 (VCons 3 VNil))
      v2 = VCons (10 :: Int) (VCons 20 VNil)
      v12 = vAppend v1 v2
      rev12 = vReverse v12
  print (vToList v12)
  print (vToList rev12)
  print (vToList (vZipWith (+) v1 (vReplicate (SS (SS (SS SZ))) 100)))
  let mat = VCons v2 (VCons (vReverse v2) (VCons (VCons 99 (VCons 88 VNil)) VNil))
  print (vToList (vConcat mat))
