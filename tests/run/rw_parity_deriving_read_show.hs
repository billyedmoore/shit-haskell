{-# LANGUAGE DerivingVia, DeriveFunctor, DeriveFoldable, DeriveTraversable, DerivingStrategies #-}
module Main where

import Data.Monoid (Product (..), Sum (..))
import Data.Ord (Down (..))

newtype Score = Score Int
  deriving stock (Eq, Show)
  deriving (Ord) via Down Int
  deriving (Semigroup, Monoid) via Sum Int

newtype Factor = Factor Int
  deriving stock (Eq, Show)
  deriving (Semigroup, Monoid) via Product Int

data BTree a
  = Tip
  | Branch (BTree a) a (BTree a)
  deriving stock (Eq, Show, Read, Functor, Foldable, Traversable)

data Rose a = Rose a [Rose a]
  deriving stock (Eq, Show, Functor, Foldable, Traversable)

infixl 6 :+:
infixl 7 :*:

data Arith
  = Lit Int
  | Arith :+: Arith
  | Arith :*: Arith
  deriving stock (Eq, Show, Read)

data Config = Config
  { cfgHost  :: String
  , cfgPort  :: Int
  , cfgRetry :: Bool
  }
  deriving stock (Eq, Show, Read)

main :: IO ()
main = do
  -- DerivingVia
  print (mconcat [Score 3, Score 5, Score 7], Score 10 < Score 5)
  print (mconcat [Factor 2, Factor 3, Factor 5])

  -- DeriveFunctor / Foldable / Traversable
  let t = Branch (Branch Tip (1 :: Int) Tip) 2 (Branch Tip 3 Tip)
  print (fmap (* 10) t)
  print (foldMap (\x -> [x * x]) t)
  print (traverse (\x -> if x > 0 then Just (x + 1) else Nothing) t)
  print (traverse (\x -> if x /= 2 then Right x else Left "hit-2") t)

  let r = Rose (1 :: Int) [Rose 2 [], Rose 3 [Rose 4 []]]
  print (fmap (+ 10) r, sum r, traverse (\x -> Just (x * 2)) r)

  -- Read / Show round-trips on records, infix constructors, and negatives
  let e = (Lit (-3) :+: Lit 4) :*: (Lit 5 :+: Lit (-2))
      sE = show e
      c = Config { cfgHost = "localhost", cfgPort = 8080, cfgRetry = True }
      sC = show c
      sT = show t
  print (sE, read sE == e)
  print (sC, read sC == c)
  print (read sT == t)
