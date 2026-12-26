{-# LANGUAGE RoleAnnotations #-}
module Main where

import Data.Coerce (coerce)

type role Box nominal
data Box a = Box a

newtype Age = Age Int

bad :: Box Int -> Box Age
bad = coerce

main :: IO ()
main = pure ()
