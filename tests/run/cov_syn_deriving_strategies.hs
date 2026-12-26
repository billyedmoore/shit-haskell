{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving, DeriveAnyClass, DerivingVia, StandaloneDeriving, DeriveFunctor, DeriveFoldable, DeriveTraversable, DeriveGeneric #-}
module Main where

import Data.Monoid (Sum(..), Product(..))
import GHC.Generics (Generic)

class Tag a where
  tag :: a -> String
  tag _ = "default-tag"

data Tree a
  = Leaf a
  | Branch (Tree a) a (Tree a)
  deriving stock (Eq, Ord, Show, Read, Functor, Foldable, Traversable, Generic)
  deriving anyclass (Tag)

newtype Score = Score Int
  deriving stock (Eq, Ord, Show, Read)
  deriving newtype (Num, Enum, Bounded)
  deriving (Semigroup, Monoid) via (Sum Int)

newtype Factor = Factor Int
  deriving stock (Eq, Show)
  deriving (Semigroup, Monoid) via (Product Int)

data InfixPair = Int :|: String
  deriving stock (Eq, Show, Read)

data StandaloneBox a = SBox a
deriving stock instance Eq a => Eq (StandaloneBox a)
deriving stock instance Show a => Show (StandaloneBox a)
deriving stock instance Functor StandaloneBox

main :: IO ()
main = do
  let t = Branch (Leaf 1) 2 (Branch (Leaf 3) 4 (Leaf (5 :: Int)))
  print (t == read (show t), sum t, fmap (* 10) t, tag t)
  print (traverse (\x -> if x > 0 then Just (x + 1) else Nothing) t)
  print (mconcat [Score 3, Score 4, Score 5], Score 2 + Score 8)
  print (mconcat [Factor 2, Factor 3, Factor 5])
  let ip = 7 :|: "sep"
  print (ip, read (show ip) == ip)
  print (fmap (+ 1) (SBox (10 :: Int)), SBox 1 == SBox (1 :: Int))
