{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
-- Regression test for kind-generics `(:@@:)`:
-- A poly-kinded closed type family `(f :: Type) :@@: _ = f` must propagate the
-- kind variable `k = Type` from a sibling argument (`x :: LoT Type`, or
-- `TailLoT x :: LoT Type`) so `(f0 x0) :@@: x` reduces to `f0 x0` even when
-- `f0 x0` is an application of an unsolved or polymorphic variable.
module Main where

import Data.Kind (Type)

data LoT (k :: Type) :: Type where
  LoT0 :: LoT Type
  (:&&:) :: a -> LoT k -> LoT (a -> k)

infixr 5 :&&:

type family TailLoT (x :: LoT (k -> l)) :: LoT l where
  TailLoT (a ':&&: as) = as

type (:@@:) :: forall k. k -> LoT k -> Type
type family f :@@: x where
  (f :: Type) :@@: _ = f
  f :@@: (a ':&&: as) = f a :@@: as

infixl 9 :@@:

newtype Wrap (f :: k) (x :: LoT k) = Wrap { unWrap :: f :@@: x }

step :: forall (f :: Type -> Type) (a :: Type) (x :: LoT Type).
        Wrap (f a) x -> f a
step (Wrap v) = v

stepTail :: forall (f :: Type -> Type) (a :: Type) (x :: LoT (Type -> Type)).
            Wrap (f a) (TailLoT x) -> f a
stepTail (Wrap v) = v

main :: IO ()
main = do
  print (step @Maybe @Int @'LoT0 (Wrap (Just 7)))
  print (stepTail @Maybe @Int @(Int ':&&: 'LoT0) (Wrap (Just 9)))
