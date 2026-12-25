{-# LANGUAGE StandaloneKindSignatures, PolyKinds, GADTs, DataKinds #-}
module Main where

import Data.Kind (Type)

type KProxy :: k -> Type
data KProxy a = KProxy deriving Show

type Expr :: Type -> Type
data Expr a where
  ELit  :: Int -> Expr Int
  EBool :: Bool -> Expr Bool
  EAdd  :: Expr Int -> Expr Int -> Expr Int
  EIf   :: Expr Bool -> Expr a -> Expr a -> Expr a

type Pair2 :: Type -> Type -> Type
data Pair2 a b = Pair2 a b deriving (Eq, Show)

type Const2 :: Type -> k -> Type
newtype Const2 a b = Const2 a deriving (Eq, Show)

eval :: Expr a -> a
eval (ELit n)     = n
eval (EBool b)    = b
eval (EAdd x y)   = eval x + eval y
eval (EIf c t e)  = if eval c then eval t else eval e

main :: IO ()
main = do
  let p1 = KProxy :: KProxy Int
      p2 = KProxy :: KProxy Maybe
      p3 = KProxy :: KProxy 'True
      e1 = EIf (EBool True) (EAdd (ELit 10) (ELit 32)) (ELit 0)
      e2 = EIf (EBool False) (EBool True) (EBool False)
      pr = Pair2 (eval e1) (eval e2)
      c1 = Const2 "poly-kind" :: Const2 String Maybe
  print (p1, p2, p3)
  print (eval e1, eval e2)
  print pr
  print c1
