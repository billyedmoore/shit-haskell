{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DerivingStrategies #-}

module Main where

import Data.Bifunctor (Bifunctor (..))

-- Higher-kinded DeriveAnyClass with drop_count inferred from class kind (T9968a / T12423).
class MyBi f where
  biTag :: f a b -> String
  biTag _ = "bi-default"

class MyF1 f where
  f1Tag :: f a -> String
  f1Tag _ = "f1-default"

data Both a b = Both a b
  deriving anyclass (MyBi, MyF1)

-- Forward-declared / mutually recursive Functor context inference (T8893).
data Outer x a = Outer (Inner x a)
  deriving (Eq, Show, Functor)

data Inner x a = Inner x a
  deriving (Eq, Show, Functor)

main :: IO ()
main = do
  putStrLn (biTag (Both (1 :: Int) True))
  putStrLn (f1Tag (Both (1 :: Int) True))
  print (fmap (+ 1) (Outer (Inner "k" (41 :: Int))))
