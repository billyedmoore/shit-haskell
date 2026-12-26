{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
-- Regression test for kind-generics `Generics.Kind.Examples.WeirdTreeR`:
-- Promoted GADT constructors mentioning `Data.Kind.Constraint` (expanded to
-- `CONSTRAINT ('BoxedRep 'Lifted)`) must canonicalize to `GHC.Types.Constraint`
-- in `ty_to_kind_tag` so closed type families (`Interpret (c ':&: d) tys`)
-- match their kind-checked `var_kinds`.
module Main where

import Data.Kind (Constraint, Type)
import Data.Typeable (Typeable, typeOf)

data LoT (k :: Type) :: Type where
  LoT0 :: LoT Type
  (:&&:) :: a -> LoT k -> LoT (a -> k)

data TyVar d k where
  VZ :: TyVar (a -> d) a
  VS :: TyVar d k -> TyVar (a -> d) k

data Atom d k where
  Var :: TyVar d k -> Atom d k
  Kon :: t -> Atom d k
  (:@:) :: Atom d (a -> b) -> Atom d a -> Atom d b
  (:&:) :: Atom d Constraint -> Atom d Constraint -> Atom d Constraint

infixl 4 :@:
infixr 3 :&:

type family HeadLoT (x :: LoT (k -> l)) :: k where
  HeadLoT (a ':&&: as) = a

type family TailLoT (x :: LoT (k -> l)) :: LoT l where
  TailLoT (a ':&&: as) = as

type InterpretVar :: forall d k. TyVar d k -> LoT d -> k
type family InterpretVar t tys where
  InterpretVar 'VZ tys = HeadLoT tys
  InterpretVar ('VS v) tys = InterpretVar v (TailLoT tys)

type Interpret :: forall d k. Atom d k -> LoT d -> k
type family Interpret t tys where
  Interpret ('Var v) tys = InterpretVar v tys
  Interpret ('Kon t) tys = t
  Interpret (f ':@: x) tys = (Interpret f tys) (Interpret x tys)
  Interpret (c ':&: d) tys = (Interpret c tys, Interpret d tys)

data Exists k (f :: LoT (k -> l) -> Type) (x :: LoT l) where
  Exists :: forall k f x (t :: k). f (t ':&&: x) -> Exists k f x

data (c :=>: f) (x :: LoT d) where
  SuchThat :: Interpret c x => f x -> (c :=>: f) x

data Field t x = Field (Interpret t x)
data (f :*: g) x = f x :*: g x

data WeirdTreeR a where
  WeirdLeafR :: (Show a, Eq t, Typeable t) => t -> a -> WeirdTreeR a

toK ::
  Exists
    Type
    ( ('Kon Show ':@: 'Var ('VS 'VZ) ':&: 'Kon Eq ':@: 'Var 'VZ ':&: 'Kon (Typeable :: Type -> Constraint) ':@: 'Var 'VZ)
        :=>: (Field ('Var 'VZ) :*: Field ('Var ('VS 'VZ)))
    )
    (a ':&&: 'LoT0) ->
  WeirdTreeR a
toK (Exists (SuchThat (Field a :*: Field x))) = WeirdLeafR a x

showWeird :: WeirdTreeR Int -> String
showWeird (WeirdLeafR t a) = show (t == t) ++ ":" ++ show (typeOf t) ++ ":" ++ show a

main :: IO ()
main = do
  let rep = Exists (SuchThat (Field True :*: Field (42 :: Int)))
  putStrLn (showWeird (toK rep))
