{-# LANGUAGE RoleAnnotations, ScopedTypeVariables #-}
module Main where

import Data.Coerce (coerce)

type role Tagged phantom representational
newtype Tagged t a = Tagged { unTagged :: a } deriving Show

newtype Meter = Meter Int deriving Show

main :: IO ()
main = do
  let x :: Tagged Int Meter
      x = Tagged (Meter 42)
      y :: Tagged String Int
      y = coerce x
      z :: [Int]
      z = coerce ([Meter 1, Meter 2, Meter 3] :: [Meter])
  print (y, z)
