module P6Orph (MyT(..), MyC(..)) where
data MyT = MyT
class MyC a where myc :: a -> Int
