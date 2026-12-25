{-# LANGUAGE QuantifiedConstraints, FlexibleContexts, RankNTypes, UndecidableInstances #-}
module Main where

class (forall a. Eq a => Eq (f a)) => Eq1 f

instance Eq1 Maybe
instance Eq1 []

eq1 :: (Eq1 f, Eq a) => f a -> f a -> Bool
eq1 = (==)

data Wrap f a = Wrap (f a)

instance (forall x. Eq x => Eq (f x), Eq a) => Eq (Wrap f a) where
  Wrap x == Wrap y = x == y

instance (forall x. Show x => Show (f x), Show a) => Show (Wrap f a) where
  show (Wrap x) = "Wrap(" ++ show x ++ ")"

main :: IO ()
main = do
  print (eq1 (Just (7 :: Int)) (Just 7))
  print (eq1 (Just (7 :: Int)) Nothing)
  print (eq1 [1, 2, 3 :: Int] [1, 2, 3])
  print (eq1 [1, 2 :: Int] [1, 3])
  print (Wrap (Just True) == Wrap (Just True))
  print (Wrap (Just True) == Wrap (Just False))
  putStrLn (show (Wrap [10, 20, 30 :: Int]))
  putStrLn (show (Wrap (Just "ok")))
