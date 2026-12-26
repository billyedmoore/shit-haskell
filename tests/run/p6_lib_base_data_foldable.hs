{-# LANGUAGE DeriveFoldable #-}
module Main where
import Data.Foldable
import Data.Monoid

data Tree a = Leaf | Node (Tree a) a (Tree a) deriving Foldable

main :: IO ()
main = do
  let t = Node (Node Leaf 1 (Node Leaf 2 Leaf)) 3 (Node Leaf 4 (Node Leaf 5 Leaf)) :: Tree Int
  print (toList t, null t, null (Leaf :: Tree Int), length t)
  print (sum t, product t, maximum t, minimum t, elem 3 t, elem 9 t)
  print (foldMap Sum t, foldMap' Product t)
  print (foldr' (:) [] t, foldl' (flip (:)) [] t)
  print (find even t, find (> 10) t)
  print (asum [Nothing, Just (10 :: Int), Just 20])
  print (toList (Right (42 :: Int) :: Either String Int), toList (Left "err" :: Either String Int))
