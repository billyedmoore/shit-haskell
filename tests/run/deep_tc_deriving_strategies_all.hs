{-# LANGUAGE DeriveAnyClass, DerivingStrategies, DerivingVia, GeneralizedNewtypeDeriving #-}
module Main where

import Data.List (sort)
import Data.Monoid (Dual (..), Product (..), Sum (..))
import Data.Ord (Down (..))

class Labelled a where
  labelOf :: a -> String
  labelOf _ = "default-label"

newtype Total = Total Int
  deriving stock (Eq, Ord, Show)
  deriving newtype (Num)
  deriving (Semigroup, Monoid) via (Sum Int)
  deriving anyclass (Labelled)

newtype Factor = Factor Int
  deriving stock (Eq, Show)
  deriving (Semigroup, Monoid) via (Product Int)
  deriving (Ord) via (Down Int)

newtype RevLog = RevLog [String]
  deriving stock (Eq, Show)
  deriving (Semigroup, Monoid) via (Dual [String])

data Status = Ok | Warn | Fail
  deriving stock (Eq, Ord, Enum, Bounded, Show)
  deriving anyclass (Labelled)

main :: IO ()
main = do
  print (mconcat [Total 3, Total 4, Total 5], labelOf (Total 1))
  print (Total 10 + Total 20)
  print (mconcat [Factor 2, Factor 3, Factor 5])
  print (sort [Factor 1, Factor 5, Factor 3, Factor 2])
  print (mconcat [RevLog ["a"], RevLog ["b"], RevLog ["c"]])
  print ([minBound .. maxBound :: Status], labelOf Ok)
