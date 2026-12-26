{-# LANGUAGE TypeFamilies, RoleAnnotations, DerivingVia, GeneralizedNewtypeDeriving,
             QuantifiedConstraints, StandaloneDeriving, FlexibleContexts,
             UndecidableInstances #-}
module Main where

import Data.Coerce (Coercible, coerce)
import Data.Monoid (Sum(..))

type role Phant phantom
newtype Phant a = Phant Int deriving (Show, Eq)

type role RepBox representational
newtype RepBox a = RepBox a deriving (Show, Eq)

data family FamWrap a
newtype instance FamWrap Int = FamInt Int deriving (Show, Eq)

newtype Score = Score Int
  deriving (Show, Eq)
  deriving (Semigroup, Monoid) via (Sum Int)

newtype LiftBox f a = LiftBox (f a)
deriving instance (Eq (f a)) => Eq (LiftBox f a)
deriving instance (Show (f a)) => Show (LiftBox f a)

coerceUnder :: (forall a b. Coercible a b => Coercible (f a) (f b)) => f Score -> f Int
coerceUnder = coerce

main :: IO ()
main = do
  let p1 = Phant 42 :: Phant String
      p2 = coerce p1 :: Phant Double
      r1 = RepBox (Score 10)
      r2 = coerceUnder r1 :: RepBox Int
      f1 = FamInt 77
      f2 = coerce f1 :: Int
      s  = Score 5 <> Score 12 <> mempty
  print (p2, r2, f2, s, LiftBox (Just s) == LiftBox (Just (Score 17)))
