{-# LANGUAGE DeriveFoldable, DeriveFunctor, DeriveTraversable #-}
module Main where

data Tree a
  = Empty
  | Leaf a
  | Branch (Tree a) a (Tree a)
  deriving (Eq, Show, Functor, Foldable, Traversable)

main :: IO ()
main = do
  let t = Branch (Leaf 1) 2 (Branch (Leaf 3) 4 Empty) :: Tree Int
  print (fmap (* 10) t)
  print (foldr (:) [] t, sum t, length t)
  print (traverse (\x -> if x > 0 then Just (x + 1) else Nothing) t)
  print (traverse (\x -> if x < 3 then Just x else Nothing) t)
