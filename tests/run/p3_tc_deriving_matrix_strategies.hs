{-# LANGUAGE DeriveAnyClass, DeriveDataTypeable, DeriveFoldable, DeriveFunctor, DeriveGeneric, DeriveTraversable, DerivingStrategies, DerivingVia, EmptyDataDeriving, GADTs, GeneralizedNewtypeDeriving, StandaloneDeriving #-}
module Main where

import Data.Data (Data, Typeable, toConstr)
import Data.Monoid (Sum(..))
import GHC.Generics (Generic)

class Describe a where
  describe :: a -> String
  describe _ = "default-describe"

data Empty
  deriving stock (Eq, Ord, Show)

data Box a = Box a a
  deriving stock (Eq, Ord, Show, Functor, Foldable, Traversable, Generic, Typeable, Data)
  deriving anyclass (Describe)

newtype Score = Score Int
  deriving stock (Show)
  deriving newtype (Eq, Ord, Num)
  deriving (Semigroup, Monoid) via (Sum Int)

data Tag a where
  TagInt  :: Int -> Tag Int
  TagBool :: Bool -> Tag Bool

deriving stock instance Show (Tag a)
deriving stock instance Eq (Tag a)

main :: IO ()
main = do
  let b = Box (1 :: Int) 2
  print (fmap (+ 10) b)
  print (sum b)
  print (traverse (\x -> Just (x * 2)) b)
  putStrLn (describe b)
  print (toConstr b)
  print ((Score 3 <> Score 4) + Score 5)
  print (TagInt 7 == TagInt 7, show (TagBool True))
  print (Nothing :: Maybe Empty)
