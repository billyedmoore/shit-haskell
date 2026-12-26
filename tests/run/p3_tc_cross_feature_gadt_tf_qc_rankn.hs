{-# LANGUAGE ConstraintKinds, DataKinds, GADTs, QuantifiedConstraints, RankNTypes, ScopedTypeVariables, TypeApplications, TypeFamilies #-}
module Main where

import Data.Kind (Type)

type family Elem f :: Type
type instance Elem [a] = a
type instance Elem (Maybe a) = a

data Witness f where
  Witness :: (forall x. Show x => Show (f x)) => f Int -> Witness f

showWitness :: (forall g. (forall x. Show x => Show (g x)) => g Int -> String) -> Witness f -> String
showWitness k (Witness fx) = k fx

data Packed a where
  Packed :: (Show (Elem f), Elem f ~ a) => f -> (f -> Elem f) -> Packed a

unpackShow :: Packed a -> String
unpackShow (Packed fx extract) = show (extract fx)

main :: IO ()
main = do
  putStrLn (showWitness show (Witness [1, 2, 3]))
  putStrLn (showWitness show (Witness (Just 99)))
  putStrLn (unpackShow (Packed ([10, 20] :: [Int]) head))
  putStrLn (unpackShow (Packed (Just "ok") (\(Just s) -> s)))
