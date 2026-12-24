{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE FlexibleContexts #-}
module Main where

-- Open type family with an equation matching an applied type `f a`
type family Inner x
type instance Inner (Maybe a) = a
type instance Inner [a] = a

type family Wrap a
type instance Wrap Int = Maybe Int
type instance Wrap Bool = [Bool]

type family ElemOf x
type instance ElemOf (f a) = a

-- Matching ElemOf (Wrap a) where Wrap a is an unreduced family application,
-- or Inner (Wrap Int) which reduces through Wrap Int -> Maybe Int -> Int
extractMaybe :: Inner (Wrap Int) -> Int
extractMaybe x = x + 1

extractList :: Inner (Wrap Bool) -> Bool
extractList b = not b

fromElem :: ElemOf (Maybe Int) -> Int
fromElem x = x * 2

main :: IO ()
main = do
  print (extractMaybe 41)
  print (extractList False)
  print (fromElem 21)
