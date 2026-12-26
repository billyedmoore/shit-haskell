{-# LANGUAGE TypeFamilies, PatternSynonyms #-}
module P5Right
  ( module P5Base
  , Box(..)
  , swapP5
  ) where

import P5Base

type instance Elem Bool = Int
data instance Box Bool = BoxTrue | BoxFalse deriving (Eq, Show)

swapP5 :: (a, b) -> (b, a)
swapP5 (a, b) = case P5Pair a b of
  P5Pair x y -> (y, x)
