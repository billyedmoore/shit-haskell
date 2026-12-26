module Main where
import Data.Foldable (toList)
import Data.Functor.Product
import Data.Functor.Sum

main :: IO ()
main = do
  let p1 = Pair (Just 2) [10, 20 :: Int]
      p2 = Pair (Just 3) [1, 2 :: Int]
  print (fmap (* 5) p1)
  print ((+) <$> p1 <*> p2)
  print (toList p1, sum p1)
  let s1 = InL (Just 7) :: Sum Maybe [] Int
      s2 = InR [1, 2, 3] :: Sum Maybe [] Int
  print (fmap (+ 1) s1, fmap (+ 1) s2)
  print (toList s1, toList s2)
  print (compare s1 s2, s1 == s1)
