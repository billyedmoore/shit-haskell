module BootB (TreeB(..), sumB) where
import {-# SOURCE #-} BootA
data TreeB = LeafB Int | NodeB TreeA TreeA
instance ValClass TreeB where
  valOf = sumB
sumB :: TreeB -> Int
sumB (LeafB n) = n
sumB (NodeB l r) = sumA l + sumA r
