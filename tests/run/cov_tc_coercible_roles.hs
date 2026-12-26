{-# LANGUAGE RoleAnnotations, ScopedTypeVariables, TypeApplications, FlexibleContexts #-}
module Main where

import Data.Coerce (Coercible, coerce)
import Data.Functor.Const (Const(..))

newtype Age = Age Int deriving Show
newtype Score = Score Age deriving Show

type role Phant phantom
data Phant a = Phant Int deriving Show

type role Repr representational
data Repr a = Repr a [a] deriving Show

liftCoerce :: (Coercible a b) => [a] -> [b]
liftCoerce = coerce

main :: IO ()
main = do
  let ages = coerce ([1, 2, 3] :: [Int]) :: [Age]
      scores = liftCoerce ages :: [Score]
      back = coerce scores :: [Int]
  print (ages, scores, back)
  -- Phantom role coercion across completely unrelated types
  let p1 = Phant 99 :: Phant Int
      p2 = coerce p1 :: Phant (String -> IO ())
  print (p1, p2)
  let c1 = Const "hello" :: Const String Int
      c2 = coerce c1 :: Const String Bool
  print (getConst c1, getConst c2)
  -- Representational role coercion
  let r1 = Repr (10 :: Int) [20, 30]
      r2 = coerce r1 :: Repr Age
  print r2
