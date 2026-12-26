module Main where
data T = T
class Eq a => C a where f :: a -> Int
instance C T where f _ = 1
main :: IO ()
main = print (f T)
