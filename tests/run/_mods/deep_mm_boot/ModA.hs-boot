module ModA (Node, Weight (..), mkLeaf) where

data Node

class Weight a where
  weight :: a -> Int

instance Weight Node

mkLeaf :: Int -> Node
