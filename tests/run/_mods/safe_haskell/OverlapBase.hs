{-# LANGUAGE Haskell2010, Safe #-}
module OverlapBase where

class Tag a where
  tag :: a -> Int

instance Tag [a] where
  tag _ = 1

class TagO a where
  tagO :: a -> Int

instance {-# OVERLAPPABLE #-} TagO [a] where
  tagO _ = 10
