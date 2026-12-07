{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE StandaloneDeriving #-}

module Main where

import Data.Ix (Ix (..))
import Data.Kind (Type)
import GHC.Generics (Generic (..))

-- GADT with kind signature and per-constructor last type parameter (T8678 / T10447).
data Box :: Type -> Type where
  EmptyBox :: Box a
  OneBox :: a -> Box a
  PairBox :: b -> b -> Box b
  deriving (Functor, Foldable, Traversable)

-- GADT with differently named result type variables (T22167).
data Swap a b where
  MkSwap :: c -> d -> Swap d c
  deriving (Eq, Show, Generic)

-- Single-nullary GADT constructor deriving Ix (T12583).
data Single a where
  MkSingle :: Single Int

deriving stock instance Eq (Single a)
deriving stock instance Ord (Single a)
deriving stock instance Show (Single a)
deriving stock instance Ix (Single a)

-- Prefix tuple application in derived Functor/Foldable/Traversable.
data PairWrap a = PairWrap ((,) a Int)
  deriving stock (Eq, Show, Functor, Foldable, Traversable)

main :: IO ()
main = do
  let b1 = fmap (+ 10) (PairBox 1 2 :: Box Int)
  print (foldr (:) [] b1)
  print (fmap (foldr (:) []) (traverse (\x -> if x > 0 then Just (x * 2) else Nothing) b1))
  print (foldr (:) [] (EmptyBox :: Box Int))
  let s1 = MkSwap True (42 :: Int)
      s2 = MkSwap True (42 :: Int)
  print (s1 == s2, show s1)
  print (to (from s1) == s2)
  print (range (MkSingle, MkSingle))
  print (index (MkSingle, MkSingle) MkSingle, inRange (MkSingle, MkSingle) MkSingle)
  let pw = PairWrap (3 :: Int, 99 :: Int)
  print (fmap (* 5) pw)
  print (foldr (:) [] pw)
  print (traverse (\x -> [x, x + 1]) pw)
