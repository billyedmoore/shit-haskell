{-# LANGUAGE TemplateHaskell #-}
module Main where
import Language.Haskell.TH.Syntax (Lift(..))
import LiftTypes (MiniTree(..))

main :: IO ()
main = do
  let t = $(let v = MNode (MLeaf (1 :: Int)) (MNode (MLeaf 2) (MLeaf 3)) in lift v)
  print t
