{-# LANGUAGE OverloadedLists, TypeFamilies #-}
-- OverloadedLists passes a list literal's length to fromListN as an ordinary Int, which the
-- instance may compare and do arithmetic on (Data.Sequence's fromListN builds a balanced tree
-- from it; nixfmt crashed with "fromList2: short list").
module Main where

import qualified Data.Foldable as F
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import GHC.Exts (IsList (..))

data Counted = Counted Int [Char] deriving Show

instance IsList Counted where
  type Item Counted = Char
  fromList xs = Counted (-1) xs
  fromListN n xs
    | n >= 0 = Counted (n * 10 + 1) (take n xs)
    | otherwise = Counted 0 []
  toList (Counted _ xs) = xs

seqs :: [Seq Int]
seqs = [[], [1], [1, 2], [1, 2, 3], [5, 4, 3, 2, 1, 0, 9, 8, 7, 6, 5, 4, 3, 2, 1]]

main :: IO ()
main = do
  print (['a', 'b', 'c'] :: Counted)
  print ([] :: Counted)
  mapM_ (\s -> print (Seq.length s, F.toList s, sum s)) seqs
  print (F.toList (['x', 'y'] :: Seq Char), Seq.index ([10, 20, 30] :: Seq Int) 2)
