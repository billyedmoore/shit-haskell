{-# LANGUAGE TemplateHaskell #-}
module Main where

import Language.Haskell.TH.Syntax (lift)
import P4THLift

main :: IO ()
main = do
  let cfg :: Config Int
      cfg = $(lift (Config "prod" (Node (Leaf (1 :: Int)) (Node (Leaf 2) (Leaf 3))) True))
  print cfg
