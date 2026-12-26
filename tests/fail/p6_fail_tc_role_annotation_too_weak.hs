{-# LANGUAGE RoleAnnotations #-}
module Main where
type role Box phantom
data Box a = Box a
main :: IO ()
main = pure ()
