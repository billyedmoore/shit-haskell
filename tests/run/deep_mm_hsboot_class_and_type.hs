module Main where

import ModA (Node (..), Weight (..), mkLeaf)
import ModB (Branch (..), branchSum)

main :: IO ()
main = do
  let b1 = Pair (One (mkLeaf 5)) DefaultBranch
      n1 = Sub b1
      b2 = Pair (One n1) (One (Leaf 7))
  print (weight (mkLeaf 3))
  print (weight b1, branchSum b1)
  print (weight n1)
  print (weight b2)
