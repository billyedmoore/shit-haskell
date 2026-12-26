{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
-- Regression test for preserving arrow kind signatures (`T :: k -> Type` and `T :: Int -> Type`)
-- in type family equations so kind variables bound in the LHS kind signature are matched
-- and substituted on the RHS rather than becoming unbound `Builtin.?`.
module Main where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))

data T (a :: k) = MkT

type family ArgKind (f :: k -> Type) :: Type
type instance ArgKind (T :: k -> Type) = k

test :: (ArgKind (T :: Int -> Type) :~: Int) -> String
test Refl = "ok"

main :: IO ()
main = putStrLn (test Refl)
