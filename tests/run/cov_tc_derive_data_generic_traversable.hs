{-# LANGUAGE DeriveDataTypeable, DeriveGeneric, DeriveFunctor, DeriveFoldable, DeriveTraversable #-}
module Main where

import Data.Data
import Data.Foldable (toList)
import GHC.Generics

data Expr a
  = EVar String
  | EVal a
  | EBin { op :: String, lhs :: Expr a, rhs :: Expr a }
  deriving (Eq, Show, Data, Typeable, Generic, Generic1, Functor, Foldable, Traversable)

incInts :: Data d => d -> d
incInts x = case cast x of
  Just (n :: Int) -> maybe x id (cast (n + 10))
  Nothing -> gmapT incInts x

main :: IO ()
main = do
  let e = EBin "+" (EVal (1 :: Int)) (EBin "*" (EVar "x") (EVal 2))
  -- Data.Data inspection and generic transform
  print (showConstr (toConstr e), constrFields (toConstr e), dataTypeName (dataTypeOf e))
  print (incInts e)
  print (gmapQ (show . toConstr) e)
  -- Functor / Foldable / Traversable
  print (toList e, sum e, fmap (* 5) e)
  print (traverse (\n -> (show n, n + 1)) e)
  -- Generic metadata
  let rep = from e
  print (datatypeName rep, moduleName rep)
