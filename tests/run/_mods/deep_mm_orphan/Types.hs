module Types
  ( Metric (..)
  , Score (..)
  ) where

data Metric = Metric Int String deriving (Eq, Show)

class Score a where
  score :: a -> Int
