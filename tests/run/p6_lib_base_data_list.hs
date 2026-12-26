module Main where
import Data.List

main :: IO ()
main = do
  print (take 10 (unfoldr (\n -> Just (n * n, n + 1)) (1 :: Int)))
  print (take 8 (iterate' (* 2) (1 :: Int)))
  print (transpose [[1, 2, 3 :: Int], [4, 5], [6, 7, 8, 9]])
  print (subsequences "abc")
  print (sort (permutations "abc"))
  print (groupBy (\a b -> even a == even b) [1, 3, 2, 4, 6, 5 :: Int])
  print (sortOn (\s -> (length s, s)) ["pear", "fig", "apple", "bat"])
  print (nub [3, 1, 4, 1, 5, 9, 2, 6, 5 :: Int])
  print (intersperse ',' "abcd", intercalate "--" ["a", "bb", "c"])
  print (stripPrefix "pre" "prefix", stripPrefix "pre" "other")
  print (inits "abc", tails "abc")
  print (partition even [1..8 :: Int], span (< 4) [1..6 :: Int], break (== 4) [1..6 :: Int])
  print (mapAccumL (\s x -> (s + x, s * x)) 1 [2, 3, 4 :: Int])
  print (mapAccumR (\s x -> (s + x, s * x)) 1 [2, 3, 4 :: Int])
  print (scanl' (+) 0 [1..5 :: Int], scanr (+) 0 [1..5 :: Int])
  print (uncons [1, 2, 3 :: Int], uncons ([] :: [Int]), unsnoc [1, 2, 3 :: Int], unsnoc ([] :: [Int]))
