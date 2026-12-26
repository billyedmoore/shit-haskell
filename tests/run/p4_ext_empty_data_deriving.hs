{-# LANGUAGE EmptyDataDecls, EmptyDataDeriving, DeriveFunctor, DeriveFoldable, DeriveTraversable #-}
module Main where

data Void1 a deriving (Eq, Ord, Show, Functor, Foldable, Traversable)

checkEq :: Void1 Int -> Void1 Int -> Bool
checkEq = (==)

main :: IO ()
main = do
  let xs = [] :: [Void1 Int]
  print (map (fmap (+1)) xs, null (concatMap (foldMap (:[])) xs))
