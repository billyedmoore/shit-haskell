{-# LANGUAGE TypeFamilies #-}
module BootA where

data A
newtype N = N Int
class C a where
  evalC :: a -> Int
type family TF a
data family DF a
instance C A
