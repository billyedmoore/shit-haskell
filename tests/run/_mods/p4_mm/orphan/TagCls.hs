module TagCls where

class Tag a where
  tagOf :: a -> String
