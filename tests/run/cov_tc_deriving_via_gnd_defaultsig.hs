{-# LANGUAGE DerivingStrategies, DerivingVia, GeneralizedNewtypeDeriving, DeriveAnyClass, DeriveGeneric, DefaultSignatures, FlexibleContexts, TypeOperators, StandaloneDeriving #-}
module Main where

import Data.Ord (Down(..))
import Data.Monoid (Alt(..), Sum(..))
import GHC.Generics

-- DefaultSignatures + Generic serialization
class GFlat f where
  gflat :: f p -> [String]

instance GFlat U1 where gflat U1 = []
instance Show c => GFlat (K1 i c) where gflat (K1 x) = [show x]
instance (GFlat a, GFlat b) => GFlat (a :*: b) where gflat (a :*: b) = gflat a ++ gflat b
instance (GFlat a, GFlat b) => GFlat (a :+: b) where
  gflat (L1 a) = "L" : gflat a
  gflat (R1 b) = "R" : gflat b
instance GFlat a => GFlat (M1 i c a) where gflat (M1 x) = gflat x

class Flatten a where
  flatten :: a -> [String]
  default flatten :: (Generic a, GFlat (Rep a)) => a -> [String]
  flatten = gflat . from

data Item = Single Int | Both String Bool
  deriving stock (Generic, Show)
  deriving anyclass (Flatten)

-- Custom DerivingVia wrapper
newtype RevOrd a = RevOrd a
  deriving (Eq, Ord) via (Down a)
  deriving stock Show

newtype FirstMaybe a = FirstMaybe (Maybe a)
  deriving (Semigroup, Monoid) via (Alt Maybe a)
  deriving stock (Eq, Show)

-- GND monad stack
newtype MyApp a = MyApp { unMyApp :: Int -> (a, Int) }
  deriving stock Functor

instance Applicative MyApp where
  pure x = MyApp (\s -> (x, s))
  MyApp f <*> MyApp x = MyApp (\s -> let (g, s1) = f s; (v, s2) = x s1 in (g v, s2))

instance Monad MyApp where
  MyApp x >>= k = MyApp (\s -> let (v, s1) = x s in unMyApp (k v) s1)

newtype WrappedApp a = WrappedApp (MyApp a)
  deriving newtype (Functor, Applicative, Monad)

main :: IO ()
main = do
  print (flatten (Single 7), flatten (Both "ok" True))
  print (compare (RevOrd (1 :: Int)) (RevOrd 5), compare (RevOrd 'z') (RevOrd 'a'))
  print (mconcat [FirstMaybe Nothing, FirstMaybe (Just (3 :: Int)), FirstMaybe (Just 9)])
  let act = do
        a <- WrappedApp (MyApp (\s -> (s + 1, s + 10)))
        b <- WrappedApp (MyApp (\s -> (s + a, s * 2)))
        pure (a, b)
  print (case act of WrappedApp (MyApp f) -> f 5)
