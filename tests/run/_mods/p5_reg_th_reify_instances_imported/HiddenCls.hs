module HiddenCls where

class Hidden a where
  hiddenTag :: a -> Int

instance Hidden Int where
  hiddenTag x = x + 1
