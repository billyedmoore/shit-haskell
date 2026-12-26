{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeOperators #-}
-- Regression test for `some-1.0.6` (`Data.GADT.Internal`):
-- Standard Haskell 98 instance head validation (without FlexibleInstances) must
-- strip kind signature wrappers around the head and its type variable arguments,
-- such as `instance k1 ~ k2 => C ((:~~:) (a :: k1) :: k2 -> Type)`.
module Main where

import Data.Kind (Type)
import Data.Type.Equality ((:~~:) (..))

class Tag (f :: k -> Type) where
  tagOf :: f a -> String

instance k1 ~ k2 => Tag ((:~~:) (a :: k1) :: k2 -> Type) where
  tagOf HRefl = "HRefl"

main :: IO ()
main = putStrLn (tagOf (HRefl :: Int :~~: Int))
