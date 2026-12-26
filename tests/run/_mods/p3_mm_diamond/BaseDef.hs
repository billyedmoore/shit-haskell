{-# LANGUAGE TypeFamilies #-}
module BaseDef (Tag(..), type F, (+++)) where

class Tag a where
  tagOf :: a -> String

type family F a

infixr 7 +++
(+++) :: Int -> Int -> Int
a +++ b = a * 10 + b
