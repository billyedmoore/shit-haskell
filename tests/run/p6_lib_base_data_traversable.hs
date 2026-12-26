{-# LANGUAGE DeriveFunctor, DeriveFoldable, DeriveTraversable #-}
module Main where
import Data.Traversable

data Bin a = Tip a | Fork (Bin a) (Bin a) deriving (Show, Eq, Functor, Foldable, Traversable)

main :: IO ()
main = do
  let t = Fork (Tip 1) (Fork (Tip 2) (Tip 3)) :: Bin Int
  print (traverse (\x -> if x > 0 then Just (x * 10) else Nothing) t)
  print (traverse (\x -> if x /= 2 then Just x else Nothing) t)
  print (mapAccumL (\acc x -> (acc + x, (acc, x))) 0 t)
  print (mapAccumR (\acc x -> (acc + x, (acc, x))) 0 t)
  print (fmapDefault (* 2) t, foldMapDefault (:[]) t)
  print (sequenceA [Just 1, Just 2, Just (3 :: Int)], sequenceA [Just 1, Nothing])
