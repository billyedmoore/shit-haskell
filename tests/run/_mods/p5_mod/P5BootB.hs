{-# LANGUAGE RoleAnnotations, TypeFamilies #-}
module P5BootB
  ( NodeB(..)
  , TagB(..)
  , WrapB(..)
  , FamB
  , ClassB(..)
  , evalB
  ) where

import P5BootA (NodeA(..), evalA)

data NodeB = LeafB Int | LinkB NodeA
data TagB = TagB Int deriving (Eq, Show)
type role WrapB nominal
newtype WrapB a = WrapB a deriving (Eq, Show)
type family FamB a
type instance FamB Int = String

class ClassB a where
  scoreB :: a -> Int

instance ClassB TagB where
  scoreB (TagB n) = n * 2

evalB :: NodeB -> Int
evalB (LeafB n) = n
evalB (LinkB a) = 2 + evalA a
