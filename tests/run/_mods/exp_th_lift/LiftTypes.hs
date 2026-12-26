{-# LANGUAGE DeriveLift #-}
module LiftTypes (MiniTree(..)) where
import Language.Haskell.TH.Syntax (Lift)

data MiniTree a = MLeaf a | MNode (MiniTree a) (MiniTree a)
  deriving (Eq, Show, Lift)
