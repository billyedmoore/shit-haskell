{-# LANGUAGE RoleAnnotations #-}
module P5BadRoleB (R(..)) where

type role R representational
newtype R a = R a deriving (Show)
