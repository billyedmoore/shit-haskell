{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- Regression test for stock deriving context inference:
--   1. darcs `FL`/`Show2`/`Show1`/`Named` pattern (GADT syntax, higher-kinded
--      field whose `Show` instance reduces to `Show2 p`, phantom witness params).
--   2. Recursive and mutually recursive datatypes (coinductive assumption and
--      least-fixpoint iteration).
--   3. Phantom type parameters (including poly-kinded / DataKinds tags with no
--      `Eq`/`Ord`/`Show` instances).
--   4. Constructor class deriving (`Functor`, `Foldable`, `Traversable`) over
--      higher-kinded GADT fields with custom instances.
module Main where

import Data.Kind (Type)

-- 1. darcs FL / Show2 / Show1 / Named pattern
class Show1 a where
  showsPrec1 :: Int -> a wX -> ShowS

class Show2 a where
  showsPrec2 :: Int -> a wX wY -> ShowS

data FL a wX wY where
  NilFL :: FL a wX wX
  (:>:) :: a wX wY -> FL a wY wZ -> FL a wX wZ

infixr 5 :>:

instance Show2 a => Show (FL a wX wZ) where
  showsPrec _ NilFL = showString "NilFL"
  showsPrec d (x :>: xs) =
    showParen (d > 5) (showsPrec2 6 x . showString " :>: " . showsPrec 5 xs)

data Named p wX wY where
  NamedP :: !Int -> ![Int] -> !(FL p wX wY) -> Named p wX wY
  deriving Show

-- Explicit forall on a GADT constructor with stock deriving:
data NamedForall p wX wY where
  NamedFP :: forall p wX wY. !Int -> !(FL p wX wY) -> NamedForall p wX wY
  deriving Show

-- Uses derived `Show (Named p wX wY)` with only `Show2 p` in scope (no `Show p`, `Show wX`, `Show wY`):
instance Show2 p => Show1 (Named p wX) where
  showsPrec1 = showsPrec

instance Show2 p => Show2 (Named p) where
  showsPrec2 = showsPrec

-- Witness tags with NO Eq/Ord/Show instances (both lifted Type and DataKinds):
data NoInstances
data State = S0 | S1 | S2

data PrimPatch wX wY = PrimPatch String

instance Show2 PrimPatch where
  showsPrec2 d (PrimPatch s) =
    showParen (d >= 11) (showString "PrimPatch " . showsPrec 11 s)

-- 2. Recursive and mutually recursive datatypes
data Tree a = Leaf a | Branch (Tree a) (Tree a)
  deriving (Eq, Show)

data MutA p wX wY where
  MutAEnd  :: FL p wX wY -> MutA p wX wY
  MutAStep :: MutB p wX wY -> MutA p wX wY
  deriving Show

data MutB p wX wY where
  MutBWrap :: MutA p wX wY -> MutB p wX wY
  deriving Show

-- 3. Phantom type parameters (lifted and poly-kinded)
data Tagged (tag :: k) a = Tagged a
  deriving (Eq, Ord, Show)

-- 4. Higher-kinded constructor class deriving (`Functor`)
class Functor2 (p :: k -> Type -> Type) where
  fmap2 :: (a -> b) -> p x a -> p x b

data Box2 p x a = Box2 (p x a)

instance Functor2 p => Functor (Box2 p x) where
  fmap f (Box2 v) = Box2 (fmap2 f v)

data NamedF p x a where
  NamedFP2 :: !Int -> Box2 p x a -> NamedF p x a
  deriving Functor

data Pair2 x a = Pair2 x a deriving Show

instance Functor2 Pair2 where
  fmap2 f (Pair2 x a) = Pair2 x (f a)

main :: IO ()
main = do
  -- darcs Named + Show1 + Show2 with non-Show witnesses and DataKinds witnesses
  let fl1 :: FL PrimPatch NoInstances NoInstances
      fl1 = PrimPatch "add" :>: PrimPatch "rm" :>: NilFL
      n1 :: Named PrimPatch NoInstances NoInstances
      n1 = NamedP 42 [1, 2] fl1
      n2 :: Named PrimPatch 'S0 'S2
      n2 = NamedP 7 [] (PrimPatch "mv" :>: NilFL)
      nf :: NamedForall PrimPatch 'S0 'S1
      nf = NamedFP 9 (PrimPatch "hunk" :>: NilFL)
  putStrLn (show n1)
  putStrLn (showsPrec1 0 n1 "")
  putStrLn (showsPrec2 0 n2 "")
  putStrLn (show nf)

  -- Recursive Tree
  let t1 = Branch (Leaf (1 :: Int)) (Branch (Leaf 2) (Leaf 3))
      t2 = Branch (Leaf (1 :: Int)) (Branch (Leaf 2) (Leaf 4))
  print (t1 == t1, t1 == t2)
  putStrLn (show t1)

  -- Mutually recursive with higher-kinded + phantom params
  let ma :: MutA PrimPatch 'S0 'S1
      ma = MutAStep (MutBWrap (MutAEnd (PrimPatch "mut" :>: NilFL)))
  putStrLn (show ma)

  -- Phantom type parameters (no Eq/Ord/Show on `NoInstances` or `'S0`)
  let tg1 :: Tagged NoInstances Int
      tg1 = Tagged 10
      tg2 :: Tagged NoInstances Int
      tg2 = Tagged 20
      tg3 :: Tagged 'S0 String
      tg3 = Tagged "ok"
  print (tg1 == tg1, tg1 < tg2, compare tg2 tg1)
  putStrLn (show tg1 ++ " " ++ show tg3)

  -- Higher-kinded Functor deriving
  let fn1 :: NamedF Pair2 NoInstances Int
      fn1 = NamedFP2 3 (Box2 (Pair2 (error "phantom unused") 10))
      NamedFP2 tag (Box2 (Pair2 _ val)) = fmap (+ 5) fn1
  print (tag, val)
