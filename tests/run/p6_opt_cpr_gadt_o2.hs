{-# LANGUAGE GADTs #-}
module Main where

data Expr a where
  LitI :: Int -> Expr Int
  AddI :: Expr Int -> Expr Int -> Expr Int
  PairE :: Expr a -> Expr b -> Expr (a, b)

eval :: Expr a -> a
eval (LitI n) = n
eval (AddI x y) = eval x + eval y
eval (PairE x y) = (eval x, eval y)

main :: IO ()
main = do
  let e = PairE (AddI (LitI 10) (LitI 32)) (PairE (LitI 7) (AddI (LitI 1) (LitI 2)))
  print (eval e)
