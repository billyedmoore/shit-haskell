{-# LANGUAGE ParallelListComp, TransformListComp, MonadComprehensions #-}
module Main where

import Data.List (sortOn)
import GHC.Exts (groupWith, sortWith, the)

maybeComp :: Maybe Int -> Maybe Int -> Maybe Int
maybeComp ma mb = [a * 10 + b | a <- ma, b <- mb, a + b > 5]

eitherComp :: Either String Int -> Either String Int -> Either String Int
eitherComp ea eb = [a + b | a <- ea, b <- eb]

main :: IO ()
main = do
  print [(a, b) | a <- [1..10 :: Int], even a | b <- ['a'..'z']]
  print [(a, b, c) | a <- [1..5 :: Int] | b <- [10,20..100 :: Int] | c <- ["p","q","r"]]
  print [[a + b | a <- [1..3 :: Int] | b <- [10,20,30]] | _ <- [1,2 :: Int]]
  let items = [("b", 2), ("a", 3), ("b", 5), ("a", 1), ("c", 4)] :: [(String, Int)]
  let grouped = [(the k, sum v) | (k, v) <- items, then group by k using groupWith]
  print (sortOn fst grouped)
  let top3 = [x | x <- [5, 1, 9, 3, 7, 2 :: Int], then sortWith by negate x, then take 3]
  print top3
  print (maybeComp (Just 2) (Just 5), maybeComp (Just 1) (Just 2), maybeComp Nothing (Just 9))
  print (eitherComp (Right 10) (Right 20), eitherComp (Left "err") (Right 20))
