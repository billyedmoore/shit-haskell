{-# LANGUAGE QuantifiedConstraints, FlexibleContexts, UndecidableInstances #-}
module Main where

data Rose f a = Rose a (f (Rose f a))

instance (Eq a, forall x. Eq x => Eq (f x)) => Eq (Rose f a) where
  Rose a fs == Rose b gs = a == b && fs == gs

instance (Show a, forall x. Show x => Show (f x)) => Show (Rose f a) where
  show (Rose a fs) = "Rose " ++ show a ++ " " ++ show fs

main :: IO ()
main = do
  let r1 = Rose (1 :: Int) [Rose 2 [], Rose 3 [Rose 4 []]]
      r2 = Rose (1 :: Int) [Rose 2 [], Rose 3 [Rose 5 []]]
  print (r1 == r1, r1 == r2)
  putStrLn (show r1)
