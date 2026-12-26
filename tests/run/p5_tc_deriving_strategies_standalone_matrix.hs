{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving, DeriveAnyClass,
             DerivingVia, StandaloneDeriving, DefaultSignatures #-}
module Main where

import Data.Monoid (Product(..))

class Label a where
  label :: a -> String
  default label :: Show a => a -> String
  label x = "L:" ++ show x

data Color = Red | Green | Blue
  deriving stock (Eq, Ord, Enum, Bounded, Show)
  deriving anyclass (Label)

newtype Factor = Factor Int
  deriving stock (Show)
  deriving newtype (Eq, Ord, Num)
  deriving (Semigroup, Monoid) via (Product Int)

deriving anyclass instance Label Factor

main :: IO ()
main = do
  print (minBound :: Color, maxBound :: Color, label Green)
  let f = Factor 3 <> Factor 7 <> mempty
  print (f, f + 1, label f)
