module NodeA (TreeA(..), sumA) where
import NodeB (TreeB(..), sumB)
data TreeA = LeafA Int | LinkB Int TreeB
sumA :: TreeA -> Int
sumA (LeafA n) = n
sumA (LinkB n b) = n + sumB b
