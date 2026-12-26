{-# LANGUAGE RoleAnnotations #-}
module RoleMod (RepBox(..), NomBox(..)) where

type role RepBox representational
newtype RepBox a = RepBox a deriving (Eq, Show)

type role NomBox nominal
data NomBox a = NomBox a deriving (Eq, Show)
