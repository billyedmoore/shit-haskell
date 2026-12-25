{-# LANGUAGE GADTs #-}
module Main where

data Expr a where
  EInt  :: Int -> Expr Int
  EBool :: Bool -> Expr Bool

eval :: Expr a -> a
eval (EInt _)  = True
eval (EBool b) = b

main :: IO ()
main = print (eval (EInt 5))
