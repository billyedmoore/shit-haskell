{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
-- Regression test for variant-1.0.3 `mapNubVariant`:
-- Given equalities whose RHS contains expandable closed type families
-- (`ds ~ ReplaceNS (IndexesOf a cs) b cs`, `rs ~ Nub ds`) must not oscillate
-- with `normalize` via `given_family_equality` un-reducing RHS families back to
-- their smaller unexpanded form.
module Main where

import Data.Kind (Type)
import GHC.TypeNats (Nat, type (+))

type family IndexesOf' (n :: Nat) (a :: k) (l :: [k]) :: [Nat] where
  IndexesOf' _ _ '[]       = '[]
  IndexesOf' n a (a ': xs) = n ': IndexesOf' (n + 1) a xs
  IndexesOf' n a (_ ': xs) = IndexesOf' (n + 1) a xs

type family IndexesOf (a :: k) (l :: [k]) :: [Nat] where
  IndexesOf x xs = IndexesOf' 0 x xs

type family ReplaceN (n :: Nat) (x :: k) (l :: [k]) :: [k] where
  ReplaceN _ _ '[]       = '[]
  ReplaceN 0 x (_ ': xs) = x ': xs
  ReplaceN n x (y ': xs) = y ': ReplaceN n x xs

type family ReplaceNS (ns :: [Nat]) (x :: k) (l :: [k]) :: [k] where
  ReplaceNS '[]       _ l = l
  ReplaceNS (n ': ns) x l = ReplaceNS ns x (ReplaceN n x l)

type family Reverse' (l :: [k]) (acc :: [k]) :: [k] where
  Reverse' '[]       acc = acc
  Reverse' (x ': xs) acc = Reverse' xs (x ': acc)

type family Reverse (l :: [k]) :: [k] where
  Reverse l = Reverse' l '[]

type family Elem (a :: k) (l :: [k]) :: Bool where
  Elem _ '[]       = 'False
  Elem a (a ': _)  = 'True
  Elem a (_ ': xs) = Elem a xs

type family If (c :: Bool) (t :: k) (f :: k) :: k where
  If 'True  t _ = t
  If 'False _ f = f

type family Nub' (l :: [k]) (acc :: [k]) :: [k] where
  Nub' '[]       acc = acc
  Nub' (x ': xs) acc = If (Elem x acc) (Nub' xs acc) (Nub' xs (x ': acc))

type family Nub (l :: [k]) :: [k] where
  Nub xs = Reverse (Nub' xs '[])

newtype V (xs :: [Type]) = V { unV :: String }

class MapVariant a b (cs :: [Type]) where
  mapVariant :: (a -> b) -> V cs -> V (ReplaceNS (IndexesOf a cs) b cs)

class LiftVariant' (xs :: [Type]) (ys :: [Type]) where
  liftVariant' :: V xs -> V ys

type LiftVariant xs ys = LiftVariant' xs ys

nubVariant :: LiftVariant xs (Nub xs) => V xs -> V (Nub xs)
nubVariant = liftVariant'

-- Exact shape of `Data.Variant.mapNubVariant` in variant-1.0.3:
mapNubVariant
  :: ( MapVariant a b cs
     , ds ~ ReplaceNS (IndexesOf a cs) b cs
     , rs ~ Nub ds
     , LiftVariant ds rs
     )
  => (a -> b) -> V cs -> V rs
mapNubVariant f = nubVariant . mapVariant f

instance MapVariant Int Bool '[Int, Bool] where
  mapVariant _ (V s) = V ("mapped:" ++ s)

instance LiftVariant' '[Bool, Bool] '[Bool] where
  liftVariant' (V s) = V ("nubbed:" ++ s)

main :: IO ()
main = do
  let v0 :: V '[Int, Bool]
      v0 = V "x"
      v1 :: V '[Bool]
      v1 = mapNubVariant (> (0 :: Int)) v0
  putStrLn (unV v1)
