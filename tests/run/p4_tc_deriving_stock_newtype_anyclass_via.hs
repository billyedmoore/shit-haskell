{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving, DeriveAnyClass, DerivingVia, DeriveGeneric, DeriveFunctor, DeriveFoldable, DeriveTraversable #-}
module Main where

import Data.Monoid (Sum(..))
import Data.Ix (Ix(..))
import GHC.Generics (Generic)

class Tag a where
  tagOf :: a -> String
  tagOf _ = "default-tag"

data Day = Mon | Tue | Wed deriving stock (Eq, Ord, Enum, Bounded, Ix, Show, Read, Generic)
                           deriving anyclass (Tag)

newtype Score = Score Int
  deriving stock (Eq, Ord, Show)
  deriving newtype (Num)
  deriving (Semigroup, Monoid) via (Sum Int)

data Box a = Box a a deriving stock (Show, Functor, Foldable, Traversable)

main :: IO ()
main = do
  print (minBound :: Day, maxBound :: Day, range (Mon, Wed), tagOf Tue)
  print (Score 3 <> Score 4 <> mempty, Score 2 + Score 5)
  print (fmap (+ (1 :: Int)) (Box 10 20), sum (Box 10 20))
  print (traverse (\x -> Just (x * (2 :: Int))) (Box 3 4))
