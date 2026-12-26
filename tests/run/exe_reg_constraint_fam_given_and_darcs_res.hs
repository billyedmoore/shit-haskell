{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- Regression test for two typechecker bugs:
-- 1. Closed constraint family givens with kind-annotated equation LHS (sbv `ValidFloat`):
--    `instance ValidFloat eb sb => Fractional (FloatingPoint eb sb)` must unpack
--    `KnownNat eb` and `KnownNat sb` without explicit kind annotations on `eb`/`sb`.
-- 2. Unannotated local bindings unifying a type-family result (`PatchId p`) against an
--    unbound meta occurring inside an argument's type (darcs `Darcs.Patch.V3.Resolution`
--    `updTodo`), plus occurs-under-family flattening (`p ~ RepoPatchV3 (PatchId p) pr`).
module Main where

import Data.Kind (Constraint, Type)
import Data.List (nub, sort)
import Data.Proxy (Proxy (..))
import Data.Type.Bool (If)
import GHC.TypeLits (ErrorMessage (..), KnownNat, Nat, TypeError, natVal, type (<=?))

--------------------------------------------------------------------------------
-- Part 1: Closed constraint family given (`ValidFloat`, sbv-14.9 pattern)
--------------------------------------------------------------------------------

type family ValidFloat (eb :: Nat) (sb :: Nat) :: Constraint where
  ValidFloat (eb :: Nat) (sb :: Nat) =
    ( KnownNat eb
    , KnownNat sb
    , If (eb <=? 11) (() :: Constraint) (TypeError ('Text "eb too large"))
    , If (sb <=? 53) (() :: Constraint) (TypeError ('Text "sb too large"))
    )

data FloatingPoint (eb :: Nat) (sb :: Nat) = FP Integer Integer Rational
  deriving (Eq, Show)

instance ValidFloat eb sb => Num (FloatingPoint eb sb) where
  FP e1 s1 x + FP _ _ y = FP e1 s1 (x + y)
  FP e1 s1 x * FP _ _ y = FP e1 s1 (x * y)
  abs (FP e s x) = FP e s (abs x)
  signum (FP e s x) = FP e s (signum x)
  fromInteger n = FP (natVal (Proxy @eb)) (natVal (Proxy @sb)) (fromInteger n)
  negate (FP e s x) = FP e s (negate x)

instance ValidFloat eb sb => Fractional (FloatingPoint eb sb) where
  FP e s x / FP _ _ y = FP e s (x / y)
  fromRational r = FP (natVal (Proxy @eb)) (natVal (Proxy @sb)) r

fpDims :: forall eb sb. ValidFloat eb sb => FloatingPoint eb sb -> (Integer, Integer)
fpDims _ = (natVal (Proxy @eb), natVal (Proxy @sb))

fpDimsForward :: ValidFloat eb sb => FloatingPoint eb sb -> (Integer, Integer)
fpDimsForward = fpDims

--------------------------------------------------------------------------------
-- Part 2: Darcs V3.Resolution `updTodo` / `findComponents` & occurs-under-family
--------------------------------------------------------------------------------

newtype MySet a = MySet { toList :: [a] }
  deriving (Eq, Show)

sEmpty :: MySet a
sEmpty = MySet []

sSingleton :: a -> MySet a
sSingleton x = MySet [x]

sNull :: MySet a -> Bool
sNull (MySet xs) = null xs

sMember :: Eq a => a -> MySet a -> Bool
sMember x (MySet xs) = elem x xs

sDelete :: Eq a => a -> MySet a -> MySet a
sDelete x (MySet xs) = MySet (filter (/= x) xs)

sMap :: Ord b => (a -> b) -> MySet a -> MySet b
sMap f (MySet xs) = MySet (nub (sort (map f xs)))

sUnion :: Ord a => MySet a -> MySet a -> MySet a
sUnion (MySet xs) (MySet ys) = MySet (nub (sort (xs ++ ys)))

instance Ord a => Semigroup (MySet a) where
  (<>) = sUnion

instance Ord a => Monoid (MySet a) where
  mempty = sEmpty

infixr 5 -|
(-|) :: Eq a => a -> MySet a -> MySet a
(-|) = sDelete

type family PatchId (p :: Type -> Type -> Type)

class Ord (PatchId p) => Ident (p :: Type -> Type -> Type) where
  ident :: p wX wY -> PatchId p

class Ord p => SignedId p where
  invertId :: p -> p

instance SignedId Int where
  invertId = negate

data DummyPrim (wX :: Type) (wY :: Type) = DummyPrim Int

data PrimWithName name (p :: Type -> Type -> Type) (wX :: Type) (wY :: Type) = PrimWithName name (p wX wY)

type instance PatchId (PrimWithName name p) = name

instance Ord name => Ident (PrimWithName name p) where
  ident (PrimWithName n _) = n

data Contexted (p :: Type -> Type -> Type) (wX :: Type) where
  Contexted :: p wX wY -> Contexted p wY

ctxId :: Ident p => Contexted p wX -> PatchId p
ctxId (Contexted p) = ident p

instance Ident p => Eq (Contexted p wX) where
  a == b = ctxId a == ctxId b

instance Ident p => Ord (Contexted p wX) where
  compare a b = compare (ctxId a) (ctxId b)

data RepoPatchV3 name (prim :: Type -> Type -> Type) (wX :: Type) (wY :: Type) where
  Prim :: PrimWithName name prim wX wY -> RepoPatchV3 name prim wX wY
  Conflictor
    :: MySet (Contexted (PrimWithName name prim) wY)
    -> Contexted (PrimWithName name prim) wY
    -> RepoPatchV3 name prim wX wY

type instance PatchId (RepoPatchV3 name prim) = name

instance Ord name => Ident (RepoPatchV3 name prim) where
  ident (Prim p) = ident p
  ident (Conflictor _ c) = ctxId c

data RL (p :: Type -> Type -> Type) (wX :: Type) (wY :: Type) where
  NilRL :: RL p wX wX
  (:<:) :: RL p wX wY -> p wY wZ -> RL p wX wZ

infixl 5 :<:

findComponents
  :: forall name (prim :: Type -> Type -> Type) (wX :: Type) (wY :: Type)
   . SignedId name
  => RL (RepoPatchV3 name prim) wX wY
  -> [[MySet name]]
findComponents = go []
  where
    go :: [[MySet name]] -> RL (RepoPatchV3 name prim) wA wB -> [[MySet name]]
    go acc NilRL = acc
    go acc (ps :<: p) =
      let todo0 = conflicts p
      in if sNull todo0
           then go acc ps
           else go (collect (sMap ctxId todo0) (sSingleton (ident p)) [sMap ctxId (allConflicts p)] ps : acc) ps

    collect
      :: MySet name
      -> MySet name
      -> [MySet name]
      -> RL (RepoPatchV3 name prim) wA wB
      -> [MySet name]
    collect todo _ res NilRL =
      if sNull todo then res else res
    collect todo done res (ps :<: p)
      | sNull todo = res
      | ident p `sMember` todo || invertId (ident p) `sMember` done =
          collect (updTodo p todo) (updDone p done) (updRes p res) ps
      | otherwise =
          collect todo done res ps

    updTodo p todo = sMap ctxId (conflicts p) <> (ident p -| todo)
    updDone p done = sSingleton (ident p) <> done
    updRes p res = sMap ctxId (allConflicts p) : res

    conflicts (Conflictor x _) = x
    conflicts _ = sEmpty

    allConflicts (Conflictor x c) = sSingleton c <> x
    allConflicts _ = sEmpty

-- Also exercise occurs-under-family flattening when the expected type wraps an
-- unbound meta inside a type constructor (`[?n]` vs `[PatchId ?p]`).
identSingleton :: Ident p => p wX wY -> [PatchId p]
identSingleton p = [ident p]

pairConflictAndId :: Ord name => RepoPatchV3 name prim wX wY -> [name]
pairConflictAndId = goPair
  where
    goPair p =
      let cids = toList (sMap ctxId (case p of { Conflictor x _ -> x; _ -> sEmpty }))
      in cids ++ identSingleton p

--------------------------------------------------------------------------------
-- Main
--------------------------------------------------------------------------------

main :: IO ()
main = do
  let f32 :: FloatingPoint 8 24
      f32 = fromRational (3 / 2) + fromInteger 1
      f64 :: FloatingPoint 11 53
      f64 = fromRational (5 / 4)
  print f32
  print f64
  print (fpDims f32)
  print (fpDimsForward f64)

  let p1 :: RepoPatchV3 Int DummyPrim () ()
      p1 = Prim (PrimWithName 1 (DummyPrim 1))
      c1 :: Contexted (PrimWithName Int DummyPrim) ()
      c1 = Contexted (PrimWithName 1 (DummyPrim 1))
      c2 :: Contexted (PrimWithName Int DummyPrim) ()
      c2 = Contexted (PrimWithName 2 (DummyPrim 2))
      p2 :: RepoPatchV3 Int DummyPrim () ()
      p2 = Conflictor (sSingleton c1) c2
      rl = NilRL :<: p1 :<: p2
  print (findComponents rl)
  print (pairConflictAndId p2)
