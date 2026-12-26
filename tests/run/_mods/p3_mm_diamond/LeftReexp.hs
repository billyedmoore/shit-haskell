{-# LANGUAGE TypeFamilies #-}
module LeftReexp (module BaseDef, Wrapped(..)) where
import BaseDef

newtype Wrapped = Wrapped Int deriving (Show)
