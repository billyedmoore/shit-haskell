{-# LANGUAGE DataKinds, FlexibleInstances, KindSignatures, PolyKinds, ScopedTypeVariables, TypeFamilies #-}
module Main where

import Data.Kind (Type)

data Pair a b = MkPair a b
type PairInt = Pair Int
data Proxy (a :: k) = Proxy

type family G (a :: k) :: Type
type instance G (a :: PairInt Bool) = Int
type instance G (a :: Pair Int Bool) = String

main :: IO ()
main = putStrLn "ok"
