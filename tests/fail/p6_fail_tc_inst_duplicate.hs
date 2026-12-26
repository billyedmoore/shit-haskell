module Main where
class C a where f :: a -> Int
instance C Int where f x = x
instance C Int where f x = x + 1
main :: IO ()
main = print (f (1 :: Int))
