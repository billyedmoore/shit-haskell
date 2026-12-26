module Main where
class C a where f :: a -> Int
instance C Int where
  f x = x
  notAMethod x = x
main :: IO ()
main = print (f (1 :: Int))
