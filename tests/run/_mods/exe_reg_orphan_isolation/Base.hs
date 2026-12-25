module Base
  ( Tag (..)
  , Box (..)
  , Local (..)
  , Extra (..)
  , Item (..)
  ) where

class Tag a where
  tag :: a -> Int

data Box = Box Int

data Local = Local Int

instance Tag Local where
  tag (Local n) = n

class Extra a where
  extra :: a -> Int

data Item = Item Int
