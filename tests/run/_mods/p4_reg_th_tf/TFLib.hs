{-# LANGUAGE TypeFamilies #-}
module TFLib
  ( ImpClosed
  , ImpOpen
  ) where

type family ImpClosed a where
  ImpClosed Int    = Bool
  ImpClosed String = Int
  ImpClosed a      = [a]

type family ImpOpen a
type instance ImpOpen Int  = Char
type instance ImpOpen Bool = Double
