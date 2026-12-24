{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Data.Kind (Type)

data Expr a where
  EInt  :: Int -> Expr Int
  EBool :: Bool -> Expr Bool
  EPair :: Expr a -> Expr b -> Expr (a, b)

-- Nested GADT pattern inside a tuple alongside a wildcard fallback:
-- refinements from the first branch must not leak to the wildcard branch.
matchPair :: (Expr a, Bool) -> String
matchPair (EInt n, True)  = "int-true:" ++ show (n + 1)
matchPair (EBool b, True) = "bool-true:" ++ show (not b)
matchPair (_, False)      = "false"
matchPair _               = "other"

-- Existential wrapper with poly-kinded GADT matched inside a tuple
data Some (f :: forall k. k -> Type) where
  Some :: forall (f :: forall k. k -> Type) k (a :: k). f a -> Some f

data Tag :: forall k. k -> Type where
  TInt  :: Tag Int
  TList :: Tag []

showSome :: (Some Tag, Int) -> String
showSome (Some TInt, n)  = "int:" ++ show n
showSome (Some TList, n) = "list:" ++ show n

main :: IO ()
main = do
  putStrLn (matchPair (EInt 10, True))
  putStrLn (matchPair (EBool False, True))
  putStrLn (matchPair (EInt 10, False))
  putStrLn (matchPair (EPair (EInt 1) (EBool True), True))
  putStrLn (showSome (Some TInt, 7))
  putStrLn (showSome (Some TList, 8))
