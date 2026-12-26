module BootA (TreeA(..), ValClass(..), sumA) where
import BootB
data TreeA = LeafA Int | NodeA TreeB
class ValClass a where valOf :: a -> Int
instance ValClass TreeA where
  valOf = sumA
sumA :: TreeA -> Int
sumA (LeafA n) = n
sumA (NodeA b) = valOf b + 1
