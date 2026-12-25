{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE NoStarIsType #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
-- Regression test for:
-- 1. TypeNats arithmetic inversion during unification (hmatrix splitRows `m - p ~ 4` with `m ~ 6`,
--    plus `+`, `-`, `*`, `x + y ~ 0`, `x * y ~ 1`, and nested arithmetic inversion).
-- 2. Visible Dependent Quantification (`forall (name :: Name) -> ...`) in `data` inline kind
--    signatures and `StandaloneKindSignatures` (fcf-family `NDFamily` / `NDFamily_` pattern).
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import GHC.Exts (Any)
import GHC.TypeLits (KnownNat, Nat, type (+), type (-), type (*), type (<=), natVal)

-- 1. TypeNats arithmetic inversion (hmatrix splitRows + general +, -, *)
data L (m :: Nat) (n :: Nat) = L Integer Integer deriving (Show)

eye :: forall n. KnownNat n => L n n
eye = let d = natVal (Proxy @n) in L d d

splitRows
  :: forall p m n. (KnownNat p, KnownNat m, KnownNat n, p <= m)
  => L m n -> (L p n, L (m - p) n)
splitRows (L _ c) =
  let r1 = natVal (Proxy @p)
      r2 = natVal (Proxy @m) - r1
  in (L r1 c, L r2 c)

splitRowsWithP
  :: forall p m n. (KnownNat p, KnownNat m, KnownNat n, p <= m)
  => L m n -> (Integer, L (m - p) n)
splitRowsWithP (L _ c) =
  let r1 = natVal (Proxy @p)
      r2 = natVal (Proxy @m) - r1
  in (r1, L r2 c)

subLeft :: forall x. KnownNat x => Proxy (x - 2) -> Integer
subLeft _ = natVal (Proxy @x)

addRight :: forall x. KnownNat x => Proxy (2 + x) -> Integer
addRight _ = natVal (Proxy @x)

addLeft :: forall x. KnownNat x => Proxy (x + 2) -> Integer
addLeft _ = natVal (Proxy @x)

mulRight :: forall x. KnownNat x => Proxy (3 * x) -> Integer
mulRight _ = natVal (Proxy @x)

mulLeft :: forall x. KnownNat x => Proxy (x * 4) -> Integer
mulLeft _ = natVal (Proxy @x)

sumZero :: forall x y. (KnownNat x, KnownNat y) => Proxy (x + y) -> (Integer, Integer)
sumZero _ = (natVal (Proxy @x), natVal (Proxy @y))

prodOne :: forall x y. (KnownNat x, KnownNat y) => Proxy (x * y) -> (Integer, Integer)
prodOne _ = (natVal (Proxy @x), natVal (Proxy @y))

nestedSub :: forall x. KnownNat x => Proxy (6 - (x + 1)) -> Integer
nestedSub _ = natVal (Proxy @x)

-- 2. VDQ in `data` inline kind signatures and `StandaloneKindSignatures` (fcf-family pattern)
data Name = N1 | N2

type family Params (name :: Name) :: Type
type instance Params 'N1 = Nat
type instance Params 'N2 = Name

data ParamsProxy (name :: Name) (ks :: Params name) = ParamsProxy
data Args (name :: Name) (ks :: Params name) = Args

type family Res (name :: Name) (ks :: Params name) (x :: Type) :: Type
type instance Res 'N1 ks x = Nat

type Exp a = a -> Type

data NDFamily_ :: forall (name :: Name) -> forall (ks :: Params name). ParamsProxy name ks -> Res name ks Any :~: r -> Args name ks -> Exp r

type NDFamily :: forall (name :: Name) -> forall (ks :: Params name). ParamsProxy name ks -> Args name ks -> Exp (Res name ks Any)
type NDFamily name proxy = NDFamily_ name proxy 'Refl

type family Eval (e :: Exp a) :: a
type instance Eval (NDFamily_ 'N1 p 'Refl a) = 42

evalNat :: forall (e :: Exp Nat). KnownNat (Eval e) => Proxy e -> Integer
evalNat _ = natVal (Proxy @(Eval e))

data DepBox :: forall (k :: Type) -> k -> Type where
  MkDepBox :: KnownNat n => Proxy n -> DepBox Nat n

unDepBox :: DepBox Nat n -> Integer
unDepBox (MkDepBox p) = natVal p

data MultiVis :: forall (a :: Type) (b :: Type) -> a -> b -> Type where
  MkMultiVis :: KnownNat n => Proxy n -> MultiVis Nat Name n 'N1

unMultiVis :: MultiVis Nat Name n 'N1 -> Integer
unMultiVis (MkMultiVis p) = natVal p

data Interleaved :: Type -> forall k -> forall (a :: k). Proxy a -> Type where
  MkInterleaved :: KnownNat n => Proxy n -> Interleaved Int Nat ('Proxy :: Proxy n)

unInterleaved :: Interleaved Int Nat ('Proxy :: Proxy n) -> Integer
unInterleaved (MkInterleaved p) = natVal p

main :: IO ()
main = do
  print (snd (splitRows eye) :: L 4 6)
  print (splitRowsWithP eye :: (Integer, L 4 6))
  print (subLeft (Proxy :: Proxy 4))
  print (addRight (Proxy :: Proxy 6))
  print (addLeft (Proxy :: Proxy 6))
  print (mulRight (Proxy :: Proxy 12))
  print (mulLeft (Proxy :: Proxy 20))
  print (sumZero (Proxy :: Proxy 0))
  print (prodOne (Proxy :: Proxy 1))
  print (nestedSub (Proxy :: Proxy 4))
  print (evalNat (Proxy @(NDFamily 'N1 ('ParamsProxy :: ParamsProxy 'N1 7) ('Args :: Args 'N1 7))))
  print (unDepBox (MkDepBox (Proxy @13)))
  print (unMultiVis (MkMultiVis (Proxy @29)))
  print (unInterleaved (MkInterleaved (Proxy @99)))
