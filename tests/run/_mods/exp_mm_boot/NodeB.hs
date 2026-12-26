module NodeB (TreeB(..), sumB) where
import {-# SOURCE #-} NodeA (TreeA, sumA)
data TreeB = LeafB Int | LinkA Int TreeA
sumB :: TreeB -> Int
sumB (LeafB n) = n
sumB (LinkA n a) = n + sumA a
