{-# LANGUAGE TypeFamilies #-}
module Def where

class C a where
  type Assoc a
  m1 :: a -> Int
  m2 :: a -> Assoc a

data T = MkT { fld :: Int } | AltT
  deriving (Show, Eq)

instance C T where
  type Assoc T = Int
  m1 (MkT n) = n + 1
  m1 AltT    = 0
  m2 (MkT n) = n * 2
  m2 AltT    = -1
