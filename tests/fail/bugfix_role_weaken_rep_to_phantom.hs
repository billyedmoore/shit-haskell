{-# LANGUAGE RoleAnnotations #-}
module Main where
type role BadPhant phantom
data BadPhant a = MkBadPhant a
main :: IO ()
main = pure ()
