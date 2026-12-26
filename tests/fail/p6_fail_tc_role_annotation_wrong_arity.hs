{-# LANGUAGE RoleAnnotations #-}
module Main where
type role Box nominal representational
data Box a = Box a
main :: IO ()
main = pure ()
