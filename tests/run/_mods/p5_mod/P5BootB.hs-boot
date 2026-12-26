{-# LANGUAGE RoleAnnotations, TypeFamilies #-}
module P5BootB
  ( NodeB
  , TagB(..)
  , WrapB(..)
  , FamB
  , ClassB(..)
  , evalB
  ) where

data NodeB
data TagB = TagB Int
type role WrapB nominal
newtype WrapB a = WrapB a
type family FamB a
class ClassB a where
  scoreB :: a -> Int
evalB :: NodeB -> Int
