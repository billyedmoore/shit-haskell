module Main where

import BootA
import BootB

main :: IO ()
main = do
  let t = NodeA 10 (ConsF (NodeA 20 EmptyF) (ConsF (NodeA 30 (ConsF (NodeA 5 EmptyF) EmptyF)) EmptyF))
  print (sumTreeA t)
