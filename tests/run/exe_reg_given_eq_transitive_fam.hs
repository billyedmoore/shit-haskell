{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}
-- Regression test for diagrams-lib `Diagrams.TwoD.Offset.bindLoc`:
-- Given equalities `V a ~ V b` and `V a ~ V2` must transitively rewrite `V b`
-- to `V2` (even when `b` precedes `a` in skolem ordering), solving `Additive (V b)`.
module Main where

data V2 a = V2 a a deriving (Show)

type family V a :: * -> *
type family N a :: *

class Additive (v :: * -> *) where
  zeroV :: Num n => v n

instance Additive V2 where
  zeroV = V2 0 0

class Transformable b where
  applyV :: Additive (V b) => V b (N b) -> b -> b

data Pt = Pt Int Int deriving (Show)
type instance V Pt = V2
type instance N Pt = Int

instance Transformable Pt where
  applyV (V2 dx dy) (Pt x y) = Pt (x + dx) (y + dy)

bindLoc :: (Transformable b, V a ~ V b, N a ~ N b, V a ~ V2, N a ~ n, Num n) => (a -> b) -> a -> b
bindLoc f x = join' (f x)
  where
    join' b = applyV zeroV b

main :: IO ()
main = print (bindLoc id (Pt 3 4))
