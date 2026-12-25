module ModA (Node (..), Weight (..), mkLeaf) where

import ModB (Branch (..), branchSum)

data Node
  = Leaf Int
  | Sub Branch

class Weight a where
  weight :: a -> Int

instance Weight Node where
  weight (Leaf n) = n
  weight (Sub b)  = 1 + branchSum b

mkLeaf :: Int -> Node
mkLeaf = Leaf
