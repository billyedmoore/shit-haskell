{-# LANGUAGE TypeFamilies #-}
module FamTypes where

data family Nullary a
data instance Nullary Int = C1 | C2 | C3 deriving (Eq, Show)
newtype instance Nullary Char = NC { unNC :: Bool } deriving (Eq, Show)

plain :: Int
plain = 1

data Plain = Plain Int Bool
