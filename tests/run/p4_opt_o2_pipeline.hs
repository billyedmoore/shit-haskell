{-# LANGUAGE GADTs, BangPatterns #-}
module Main where

import Data.List (foldl')

data Expr a where
  ELit :: Int -> Expr Int
  EAdd :: Expr Int -> Expr Int -> Expr Int
  EMul :: Expr Int -> Expr Int -> Expr Int
  EEq  :: Expr Int -> Expr Int -> Expr Bool
  EIf  :: Expr Bool -> Expr a -> Expr a -> Expr a

eval :: Expr a -> a
eval (ELit n)     = n
eval (EAdd x y)   = eval x + eval y
eval (EMul x y)   = eval x * eval y
eval (EEq x y)    = eval x == eval y
eval (EIf c t f)  = if eval c then eval t else eval f

data Acc = Acc { aSum :: !Int, aProd :: !Int, aCount :: !Int }

step :: Acc -> Int -> Acc
step (Acc s p c) x = Acc (s + x) ((p * (x + 1)) `mod` 1000003) (c + 1)

main :: IO ()
main = do
  let e = EIf (EEq (EAdd (ELit 3) (ELit 4)) (ELit 7))
              (EMul (ELit 6) (EAdd (ELit 2) (ELit 5)))
              (ELit 0)
      acc = foldl' step (Acc 0 1 0) [1..20]
      xs = map (\x -> x * x - 1) (filter odd [1..30])
  print (eval e, aSum acc, aProd acc, aCount acc, sum xs)
