{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeOperators #-}
module Main where

import Data.Proxy (Proxy(..))
import GHC.TypeLits (KnownNat, KnownSymbol, Nat, Symbol, natVal, symbolVal)

type PairList a = [(a, a)]

-- Stock deriving through a type synonym expanding to list-of-tuples
newtype Wrapper a = Wrapper (PairList a)
  deriving stock (Eq, Ord, Show)

-- DeriveAnyClass with KnownNat / KnownSymbol / reflexive equality in class context
class (KnownNat n, KnownSymbol s, n ~ n) => Tagged (n :: Nat) (s :: Symbol) a where
  tagOf :: Proxy n -> Proxy s -> a -> String
  tagOf pn ps _ = symbolVal ps ++ "#" ++ show (natVal pn)

data Item = Item Int
  deriving stock (Eq, Show)
  deriving anyclass (Tagged 42 "item")

main :: IO ()
main = do
  let w1 = Wrapper [(1 :: Int, 2), (3, 4)]
      w2 = Wrapper [(1 :: Int, 2), (3, 5)]
  print (w1 == w1, w1 < w2)
  print w1
  putStrLn (tagOf (Proxy :: Proxy 42) (Proxy :: Proxy "item") (Item 7))
