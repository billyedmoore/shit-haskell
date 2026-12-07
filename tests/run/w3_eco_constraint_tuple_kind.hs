{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
module Main where

import Data.Kind (Constraint)

-- Minimized constraints / servant repro:
-- Bidirectional constraint-tuple kind checking in `:-`, `Dict`, and `:: Constraint`.
data Dict p where
  Dict :: p => Dict p

newtype a :- b = Sub (a => Dict b)

infixr 9 :-

(\\) :: a => (b => r) -> (a :- b) -> r
r \\ Sub Dict = r

weaken1 :: (a, b) :- a
weaken1 = Sub Dict

weaken2 :: (a, b) :- b
weaken2 = Sub Dict

nested :: ((a, b), c) :- a
nested = Sub Dict

top :: a :- ()
top = Sub Dict

asConstraint :: Dict ((a, b) :: Constraint) -> Dict a
asConstraint Dict = Dict

main :: IO ()
main = do
  let d1 :: Dict (Show Int, Eq Int)
      d1 = Dict
  case asConstraint d1 of
    Dict -> putStrLn (show (42 :: Int))
  putStrLn (show (7 :: Int) \\ (weaken1 :: (Show Int, Eq Int) :- Show Int))
  putStrLn (show (9 :: Int) \\ (nested :: ((Show Int, Eq Int), Ord Int) :- Show Int))
  putStrLn (case top :: Show Int :- () of Sub Dict -> "ok")
