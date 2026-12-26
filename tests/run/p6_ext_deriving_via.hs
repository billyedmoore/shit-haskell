{-# LANGUAGE DerivingVia #-}
module Main where
import Data.Monoid (Sum(..))

newtype MyInt = MyInt Int
  deriving (Show, Eq)
  deriving (Semigroup, Monoid) via (Sum Int)

newtype PairWrap a b = PairWrap (a, b)
instance (Semigroup a, Semigroup b) => Semigroup (PairWrap a b) where
  PairWrap (a1, b1) <> PairWrap (a2, b2) = PairWrap (a1 <> a2, b1 <> b2)

newtype Stats = Stats (MyInt, String)
  deriving (Show, Eq)
  deriving Semigroup via (PairWrap MyInt String)

main :: IO ()
main = do
  print (mconcat [MyInt 3, MyInt 4, MyInt 5])
  print (Stats (MyInt 1, "a") <> Stats (MyInt 2, "b"))
