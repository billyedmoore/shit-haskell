{-# LANGUAGE QuantifiedConstraints, RankNTypes, FlexibleContexts, UndecidableInstances #-}
module Main where

data Rose f a = Rose a (f (Rose f a))

instance (forall x. Eq x => Eq (f x), Eq a) => Eq (Rose f a) where
  Rose x xs == Rose y ys = x == y && xs == ys

instance (forall x. Ord x => Ord (f x), forall x. Eq x => Eq (f x), Ord a) => Ord (Rose f a) where
  compare (Rose x xs) (Rose y ys) =
    case compare x y of
      EQ -> compare xs ys
      o  -> o

instance (forall x. Show x => Show (f x), Show a) => Show (Rose f a) where
  showsPrec d (Rose x xs) =
    showParen (d > 10) $ showString "Rose " . showsPrec 11 x . showChar ' ' . showsPrec 11 xs

data Free f a = Pure a | Free (f (Free f a))

instance (forall x. Eq x => Eq (f x), Eq a) => Eq (Free f a) where
  Pure a  == Pure b  = a == b
  Free fa == Free fb = fa == fb
  _       == _       = False

instance (forall x. Show x => Show (f x), Show a) => Show (Free f a) where
  showsPrec d (Pure a) = showParen (d > 10) $ showString "Pure " . showsPrec 11 a
  showsPrec d (Free f) = showParen (d > 10) $ showString "Free " . showsPrec 11 f

main :: IO ()
main = do
  let r1 = Rose (1 :: Int) [Rose 2 [], Rose 3 [Rose 4 []]]
      r2 = Rose (1 :: Int) [Rose 2 [], Rose 3 [Rose 5 []]]
      rm = Rose "root" (Just (Rose "child" Nothing))
  print (r1 == r1, r1 == r2, compare r1 r2)
  print r1
  print rm

  let f1 = Free [Pure (10 :: Int), Free [Pure 20, Pure 30]]
      f2 = Free [Pure (10 :: Int), Free [Pure 20, Pure 30]]
      f3 = Free [Pure (10 :: Int)]
  print (f1 == f2, f1 == f3)
  print f1
