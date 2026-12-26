module Main where
import Data.Functor.Contravariant
import Data.List (sortBy)

main :: IO ()
main = do
  let isEven = Predicate even :: Predicate Int
      evenLen = contramap length isEven :: Predicate String
  print (map (getPredicate evenLen) ["", "a", "ab", "abc", "abcd"])
  let byLen = contramap length (defaultComparison :: Comparison Int) :: Comparison String
  print (sortBy (getComparison byLen) ["pear", "a", "kiwi", "hi"])
  let sameMod3 = contramap (`mod` 3) (defaultEquivalence :: Equivalence Int)
  print (getEquivalence sameMod3 1 4, getEquivalence sameMod3 1 5)
  let op = contramap (* 2) (Op show :: Op String Int)
  print (getOp op 21)
