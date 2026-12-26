{-# LANGUAGE GADTs, TypeFamilies, RankNTypes, ExistentialQuantification,
             ScopedTypeVariables, TypeApplications, PolyKinds, DataKinds,
             KindSignatures #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))

data Nat = Z | S Nat

type family Add (a :: Nat) (b :: Nat) :: Nat where
  Add 'Z     b = b
  Add ('S a) b = 'S (Add a b)

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec 'Z a
  VCons :: a -> Vec n a -> Vec ('S n) a

vAppend :: Vec n a -> Vec m a -> Vec (Add n m) a
vAppend VNil         ys = ys
vAppend (VCons x xs) ys = VCons x (vAppend xs ys)

vToList :: Vec n a -> [a]
vToList VNil         = []
vToList (VCons x xs) = x : vToList xs

data SomeVec a where
  SomeVec :: forall (n :: Nat) a. Vec n a -> SomeVec a

withSomeVec :: forall a r. SomeVec a -> (forall (n :: Nat). Vec n a -> r) -> r
withSomeVec (SomeVec v) k = k v

class KnownKind (k :: j) where
  kindTag :: Proxy k -> String

instance KnownKind 'Z where
  kindTag _ = "Z"

instance KnownKind n => KnownKind ('S n) where
  kindTag _ = "S(" ++ kindTag (Proxy @n) ++ ")"

instance KnownKind Int where
  kindTag _ = "Int"

main :: IO ()
main = do
  let v1 = VCons (1 :: Int) (VCons 2 VNil)
      v2 = VCons (3 :: Int) (VCons 4 (VCons 5 VNil))
      sv = SomeVec (vAppend v1 v2)
  print (withSomeVec @Int sv vToList)
  putStrLn (kindTag (Proxy @('S ('S 'Z))))
  putStrLn (kindTag (Proxy @Int))
