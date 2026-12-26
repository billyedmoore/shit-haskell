{-# LANGUAGE RoleAnnotations, TypeFamilies #-}
module Main where
type family F a
type role BadNom representational
data BadNom a = MkBadNom (F a)
main :: IO ()
main = pure ()
