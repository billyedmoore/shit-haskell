module Main where

import Data.Coerce (coerce)
import RoleMod

newtype Age = Age Int deriving (Eq, Show)

main :: IO ()
main = do
  let r :: RepBox Age
      r = coerce (RepBox (42 :: Int))
      n :: NomBox Int
      n = NomBox 7
  print (r, n)
