{-# LANGUAGE TypeFamilies, FlexibleInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}
module P5Left
  ( module P5Base
  , Box(..)
  , leftSum
  ) where

import P5Base

type instance Elem Int = String
newtype instance Box Int = BoxInt Int deriving (Eq, Show)

-- Orphan instance for Tag [Int]
instance Tag [Int] where
  tagOf xs = "ints:" ++ show (length xs)

leftSum :: [Int] -> Int
leftSum = specSum
