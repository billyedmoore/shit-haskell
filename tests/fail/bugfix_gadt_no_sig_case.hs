{-# LANGUAGE GADTs #-}
module Main where
data T a where
  TInt :: Int -> T Int
f x = case x of
  TInt n -> n
main :: IO ()
main = print (f (TInt 1))
