{-# LANGUAGE GADTs, DataKinds, TypeFamilies, TypeOperators, ScopedTypeVariables, StandaloneKindSignatures #-}
module Main where

import Data.Kind (Type)

-- Typed lambda calculus with de Bruijn indices (classic GADT + DataKinds stress test!)
data Idx (env :: [Type]) (a :: Type) where
  IZ :: Idx (a ': env) a
  IS :: Idx env a -> Idx (b ': env) a

data Env (env :: [Type]) where
  ENil  :: Env '[]
  ECons :: a -> Env env -> Env (a ': env)

lookupEnv :: Idx env a -> Env env -> a
lookupEnv IZ (ECons x _) = x
lookupEnv (IS i) (ECons _ xs) = lookupEnv i xs

data Term (env :: [Type]) (a :: Type) where
  TVar :: Idx env a -> Term env a
  TLit :: Int -> Term env Int
  TAdd :: Term env Int -> Term env Int -> Term env Int
  TLam :: Term (a ': env) b -> Term env (a -> b)
  TApp :: Term env (a -> b) -> Term env a -> Term env b
  TIf0 :: Term env Int -> Term env a -> Term env a -> Term env a

eval :: Env env -> Term env a -> a
eval env (TVar i) = lookupEnv i env
eval _   (TLit n) = n
eval env (TAdd a b) = eval env a + eval env b
eval env (TLam body) = \x -> eval (ECons x env) body
eval env (TApp f x) = eval env f (eval env x)
eval env (TIf0 c t f) = if eval env c == 0 then eval env t else eval env f

main :: IO ()
main = do
  -- (\x -> \y -> if x == 0 then y + 10 else x + y)
  let fn = TLam (TLam (TIf0 (TVar (IS IZ)) (TAdd (TVar IZ) (TLit 10)) (TAdd (TVar (IS IZ)) (TVar IZ))))
      app1 = TApp (TApp fn (TLit 0)) (TLit 5)
      app2 = TApp (TApp fn (TLit 7)) (TLit 5)
      -- Higher-order: (\f -> f (f 3)) (\z -> z + 10)
      twice = TLam (TApp (TVar IZ) (TApp (TVar IZ) (TLit 3)))
      add10 = TLam (TAdd (TVar IZ) (TLit 10))
  print (eval ENil app1, eval ENil app2, eval ENil (TApp twice add10))
