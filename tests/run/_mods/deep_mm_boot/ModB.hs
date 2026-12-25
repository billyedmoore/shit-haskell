module ModB (Branch (..), branchSum) where

import {-# SOURCE #-} ModA (Node, Weight (..), mkLeaf)

data Branch
  = One Node
  | Pair Branch Branch
  | DefaultBranch

instance Weight Branch where
  weight (One n)       = weight n
  weight (Pair l r)    = weight l + weight r
  weight DefaultBranch = weight (mkLeaf 10)

branchSum :: Branch -> Int
branchSum = weight
