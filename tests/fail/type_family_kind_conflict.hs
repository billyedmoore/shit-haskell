{-# LANGUAGE DataKinds, FlexibleInstances, KindSignatures, PolyKinds, ScopedTypeVariables, TypeFamilies #-}
module Main where

import Data.Kind (Type)

type family MyKind :: Type
type instance MyKind = Bool

data Proxy (a :: k) = Proxy

class C2 (a :: k) where
  type F2 a :: Type
  mkF2 :: Proxy a -> F2 a

instance C2 (a :: MyKind) where
  type F2 a = Int
  mkF2 _ = 42

instance C2 (a :: Bool) where
  type F2 a = Char
  mkF2 _ = 'x'

main :: IO ()
main = putStrLn "ok"
