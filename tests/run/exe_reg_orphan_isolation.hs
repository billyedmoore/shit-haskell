module Main where

import Base (Box (..), Extra (..), Item (..), Local (..), Tag (..))
import MidExtra ()
import UseA (useA)
import UseB (useB)
import TransitiveA (useATransitive)

main :: IO ()
main = do
  print (useA (Box 1))
  print (useB (Box 1))
  print (useATransitive (Box 2))
  print (extra (Item 7))
  print (tag (Local 5))
