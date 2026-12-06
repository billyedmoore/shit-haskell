{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import Data.Kind (Type)

type family F a where
  F Int = Bool :: Type
  F a   = (a :: Type, Int :: Type) :: Type

pairId :: (Int :: Type, Bool :: Type) -> (Int, Bool :: Type)
pairId (x, y) = (x, y)

unboxedId :: (# Int :: Type, Bool :: Type #) -> (# Int, Bool :: Type #)
unboxedId (# x, y #) = (# x, y #)

fromF :: F Int -> F String -> (Bool, (String, Int))
fromF b p = (b, p)

main :: IO ()
main = do
  print (pairId (10, True))
  case unboxedId (# 20, False #) of
    (# a, b #) -> print (a, b)
  print (fromF True ("ok", 3))
