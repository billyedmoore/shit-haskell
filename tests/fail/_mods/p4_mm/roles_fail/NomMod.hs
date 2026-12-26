{-# LANGUAGE RoleAnnotations #-}
module NomMod (NomBox(..)) where

type role NomBox nominal
data NomBox a = NomBox a deriving Show
