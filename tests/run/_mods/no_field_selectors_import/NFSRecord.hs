{-# LANGUAGE NoFieldSelectors, DuplicateRecordFields #-}
module NFSRecord (Node (..), mkNode) where

data Node = Node { props :: [String], after :: Int }

mkNode :: Node
mkNode = Node { props = ["a", "b"], after = 3 }
