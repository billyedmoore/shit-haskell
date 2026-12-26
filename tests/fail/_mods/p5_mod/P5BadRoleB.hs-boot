{-# LANGUAGE RoleAnnotations #-}
module P5BadRoleB (R(..)) where

type role R phantom
newtype R a = R a
