{-# LANGUAGE NoStarIsType, TypeOperators, TypeFamilies #-}
module Main where
import Data.Kind (Type)

type family (a :: Type) * (b :: Type) :: Type where
  a * b = (a, b)

val :: Int * Bool
val = (42, True)

main :: IO ()
main = print val
