{-# LANGUAGE PolyKinds, DataKinds, GADTs, KindSignatures, StandaloneKindSignatures,
             TypeFamilies, TypeOperators, ScopedTypeVariables, TypeApplications,
             MagicHash, FlexibleInstances #-}
-- Polymorphic kind inference for data, class, type families, standalone kind signatures,
-- explicit forall in kinds, and representation-polymorphic TYPE r.
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import GHC.Exts (Int#, (+#), Int(..), TYPE, RuntimeRep(..), Levity(..))
import GHC.TypeLits (Nat, Symbol)

-- Inferred poly-kinded datatypes.
data P a = P
data Apply f a = Apply (f a)
data H (f :: k1 -> k2) (a :: k1) = H

-- Standalone kind signature with explicit forall.
type S :: forall k. k -> Type
data S a = S

-- GADT with trailing forall kind signature.
data G :: forall k. k -> Type where
  MkG :: G a

-- Poly-kinded typeclass with instances at multiple kinds.
class Tagged (a :: k) where
  tag :: Proxy a -> String

instance Tagged Int where tag _ = "Int::Type"
instance Tagged Maybe where tag _ = "Maybe::Type->Type"
instance Tagged 'True where tag _ = "True::Bool"
instance Tagged 42 where tag _ = "42::Nat"
instance Tagged "ok" where tag _ = "ok::Symbol"

-- Associated type family in a poly-kinded class.
class HasKey (a :: k) where
  type Key a :: Type
  keyVal :: Proxy a -> Key a

instance HasKey 'True where
  type Key 'True = Int
  keyVal _ = 1

instance HasKey Maybe where
  type Key Maybe = String
  keyVal _ = "maybe"

-- Closed poly-kinded type family.
type family Id a where
  Id a = a

-- Open poly-kinded type family with explicit kind variable.
type family Wrap (a :: k) :: Type
type instance Wrap Int = Bool
type instance Wrap Maybe = Int
type instance Wrap 'True = String

-- Higher-kinded synonym and TYPE r.
type App2 f a b = f a b

-- Representation-polymorphic datatype and class using TYPE r.
data RepTag (a :: TYPE r) = RepTag

class RepName (a :: TYPE r) where
  repName :: RepTag a -> String

instance RepName Int where repName _ = "Int::Type"
instance RepName Int# where repName _ = "Int#::TYPE IntRep"

addIntHash :: (Int# -> Int) -> Int# -> Int
addIntHash f x = f x

useApply :: Apply Maybe Int -> Int
useApply (Apply (Just n)) = n
useApply (Apply Nothing) = 0

useId :: Id Int -> Id Maybe Int -> Int
useId x (Just y) = x + y
useId x Nothing = x

main :: IO ()
main = do
  let _p1 = P :: P Int
      _p2 = P :: P Maybe
      _p3 = P :: P 'True
      _p4 = S :: S (Either Int)
      _p5 = MkG :: G "hello"
      _p6 = H :: H Either Int
      _p7 = H :: H (Apply Maybe) Int
  print (useApply (Apply (Just 7)))
  print (useId 10 (Just 32))
  putStrLn (tag (Proxy :: Proxy Int))
  putStrLn (tag (Proxy :: Proxy Maybe))
  putStrLn (tag (Proxy :: Proxy 'True))
  putStrLn (tag (Proxy :: Proxy 42))
  putStrLn (tag (Proxy :: Proxy "ok"))
  print (keyVal (Proxy :: Proxy 'True))
  putStrLn (keyVal (Proxy :: Proxy Maybe))
  print (True :: Wrap Int)
  print (99 :: Wrap Maybe)
  putStrLn ("yes" :: Wrap 'True)
  print (Left 5 :: App2 Either Int Bool)
  putStrLn (repName (RepTag :: RepTag Int))
  putStrLn (repName (RepTag :: RepTag Int#))
  print (addIntHash (\(x :: Int#) -> I# (x +# 1#)) 41#)
