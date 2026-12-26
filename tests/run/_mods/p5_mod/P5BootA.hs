{-# LANGUAGE TypeFamilies #-}
module P5BootA
  ( NodeA(..)
  , evalA
  ) where

import {-# SOURCE #-} P5BootB

data NodeA = LeafA Int | LinkA NodeB

type instance FamB NodeA = Int

instance ClassB NodeA where
  scoreB (LeafA n) = n
  scoreB (LinkA b) = evalB b

evalA :: NodeA -> Int
evalA (LeafA n) = n
evalA (LinkA b) = 1 + evalB b
