{-# LANGUAGE TypeFamilies, DataKinds, PolyKinds, UndecidableInstances,
             TypeApplications, ScopedTypeVariables #-}
module Main where

import Data.Proxy

type family TypeEq (a :: k) (b :: k) :: Bool where
  TypeEq a a = 'True
  TypeEq a b = 'False

-- Coincident overlapping equations
type family AndB (a :: Bool) (b :: Bool) :: Bool where
  AndB 'False _      = 'False
  AndB _      'False = 'False
  AndB 'True  'True  = 'True

class KnownBool (b :: Bool) where
  boolVal :: Proxy b -> Bool

instance KnownBool 'True  where boolVal _ = True
instance KnownBool 'False where boolVal _ = False

-- Coincident equation reduces even when first argument is a type variable `x`!
coincidentRight :: forall (x :: Bool). Proxy x -> Bool
coincidentRight _ = boolVal (Proxy @(AndB x 'False))

main :: IO ()
main = do
  print (boolVal (Proxy @(TypeEq Int Int)))
  print (boolVal (Proxy @(TypeEq Int Bool)))
  print (boolVal (Proxy @(AndB 'True 'True)))
  print (boolVal (Proxy @(AndB 'False 'True)))
  print (coincidentRight (Proxy @'True))
