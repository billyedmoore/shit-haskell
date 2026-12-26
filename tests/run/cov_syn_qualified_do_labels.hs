{-# LANGUAGE QualifiedDo, OverloadedLabels, DataKinds, MultiParamTypeClasses, FlexibleInstances, ScopedTypeVariables, TypeApplications #-}
module Main where

import Prelude
import qualified Prelude as P
import GHC.OverloadedLabels (IsLabel(..))
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import Data.Proxy (Proxy(..))

newtype Key (s :: Symbol) = Key String deriving Show

instance KnownSymbol s => IsLabel s (Key s) where
  fromLabel = Key (symbolVal (Proxy @s))

newtype Getter = Getter ([(String, Int)] -> Maybe Int)

instance KnownSymbol s => IsLabel s Getter where
  fromLabel = Getter (lookup (symbolVal (Proxy @s)))

runGet :: Getter -> [(String, Int)] -> Maybe Int
runGet (Getter f) = f

calc :: Maybe Int
calc = P.do
  x <- Just (10 :: Int)
  y <- Just 20
  let z = x + y
  Just w <- Just (Just (z * 2))
  P.pure w

main :: IO ()
main = do
  print calc
  print (#alpha :: Key "alpha")
  print (#"with-dash" :: Key "with-dash")
  let env = [("x", 7), ("y", 11), ("with-dash", 99)]
  print (runGet #x env, runGet #y env, runGet #"with-dash" env, runGet #missing env)
