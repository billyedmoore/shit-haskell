{-# LANGUAGE GADTs, DataKinds, TypeOperators, TypeFamilies, StandaloneDeriving, RankNTypes, ScopedTypeVariables #-}
module Main where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(..))

data Nat = Z | S Nat

type family Add (m :: Nat) (n :: Nat) :: Nat where
  Add 'Z n = n
  Add ('S m) n = 'S (Add m n)

data Vec (n :: Nat) a where
  VNil  :: Vec 'Z a
  VCons :: a -> Vec n a -> Vec ('S n) a

deriving instance Show a => Show (Vec n a)

vhead :: Vec ('S n) a -> a
vhead (VCons x _) = x

vappend :: Vec m a -> Vec n a -> Vec (Add m n) a
vappend VNil ys = ys
vappend (VCons x xs) ys = VCons x (vappend xs ys)

vzip :: Vec n a -> Vec n b -> Vec n (a, b)
vzip VNil VNil = VNil
vzip (VCons x xs) (VCons y ys) = VCons (x, y) (vzip xs ys)

-- Record GADT + Existential wrapper
data TypedVal a where
  TInt  :: { tIntVal :: Int } -> TypedVal Int
  TStr  :: { tStrVal :: String } -> TypedVal String
  TPair :: TypedVal a -> TypedVal b -> TypedVal (a, b)

data SomeVal where
  SomeVal :: Show a => TypedVal a -> SomeVal

evalTV :: TypedVal a -> a
evalTV (TInt n) = n
evalTV (TStr s) = s
evalTV (TPair x y) = (evalTV x, evalTV y)

-- Nested GADT matching + singleton witness
data STy a where
  SInt  :: STy Int
  SBool :: STy Bool
  SPair :: STy a -> STy b -> STy (a, b)

eqSTy :: STy a -> STy b -> Maybe (a :~: b)
eqSTy SInt SInt = Just Refl
eqSTy SBool SBool = Just Refl
eqSTy (SPair a1 b1) (SPair a2 b2) = do
  Refl <- eqSTy a1 a2
  Refl <- eqSTy b1 b2
  Just Refl
eqSTy _ _ = Nothing

castWith :: STy a -> STy b -> a -> Maybe b
castWith ta tb x = case eqSTy ta tb of
  Just Refl -> Just x
  Nothing -> Nothing

main :: IO ()
main = do
  let v1 = VCons 1 (VCons 2 VNil)
      v2 = VCons 3 (VCons 4 VNil)
  print (vhead v1, vappend v1 v2, vzip v1 v2)
  let vals = [SomeVal (TInt 10), SomeVal (TStr "hi"), SomeVal (TPair (TInt 3) (TStr "x"))]
  print [case sv of SomeVal tv -> show (evalTV tv) | sv <- vals]
  print (tIntVal (TInt 55), tStrVal (TStr "rec"))
  print (castWith (SPair SInt SBool) (SPair SInt SBool) (5, True))
  print (castWith (SPair SInt SBool) (SPair SInt SInt) (5, True))
