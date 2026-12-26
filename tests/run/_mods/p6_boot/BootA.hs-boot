module BootA (TreeA, ValClass(..), sumA) where
data TreeA
class ValClass a where valOf :: a -> Int
sumA :: TreeA -> Int
