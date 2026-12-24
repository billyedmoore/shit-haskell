{-# LANGUAGE Haskell2010, Safe #-}
module OverlapBase where

class Tag a where
  tag :: a -> Int

instance Tag [a] where
  tag _ = 1
