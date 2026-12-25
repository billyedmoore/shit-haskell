{-# LANGUAGE DataKinds, FlexibleInstances, FunctionalDependencies, GADTs, KindSignatures, MultiParamTypeClasses, ScopedTypeVariables, TypeOperators, UndecidableInstances #-}
module Main where

import Data.Kind (Type)

data HList (ts :: [Type]) where
  HNil  :: HList '[]
  HCons :: t -> HList ts -> HList (t ': ts)

data Nat = Z | S Nat
data Idx (n :: Nat) = Idx

class HLookup (n :: Nat) (ts :: [Type]) a | n ts -> a where
  hLookup :: Idx n -> HList ts -> a

instance HLookup 'Z (a ': ts) a where
  hLookup _ (HCons x _) = x

instance HLookup n ts a => HLookup ('S n) (b ': ts) a where
  hLookup _ (HCons _ xs) = hLookup (Idx :: Idx n) xs

class HAppend (xs :: [Type]) (ys :: [Type]) (zs :: [Type]) | xs ys -> zs where
  hAppend :: HList xs -> HList ys -> HList zs

instance HAppend '[] ys ys where
  hAppend HNil ys = ys

instance HAppend xs ys zs => HAppend (x ': xs) ys (x ': zs) where
  hAppend (HCons x xs) ys = HCons x (hAppend xs ys)

main :: IO ()
main = do
  let h1 = HCons (42 :: Int) (HCons "hello" HNil)
      h2 = HCons True (HCons (3.5 :: Double) HNil)
      hAll = hAppend h1 h2
      v0 :: Int
      v0 = hLookup (Idx :: Idx 'Z) hAll
      v1 :: String
      v1 = hLookup (Idx :: Idx ('S 'Z)) hAll
      v2 :: Bool
      v2 = hLookup (Idx :: Idx ('S ('S 'Z))) hAll
      v3 :: Double
      v3 = hLookup (Idx :: Idx ('S ('S ('S 'Z)))) hAll
  print (v0, v1, v2, v3)
