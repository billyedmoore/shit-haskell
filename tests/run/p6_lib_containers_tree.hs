module Main where
import Data.Tree

main :: IO ()
main = do
  let t = Node (1 :: Int)
            [ Node 2 [Node 4 [], Node 5 []]
            , Node 3 [Node 6 []]
            ]
  print (flatten t)
  print (levels t)
  print (foldTree (\x xs -> x + sum xs) t)
  let u = unfoldTree (\n -> (n, if n > 1 then [n `div` 2, n - 1] else [])) (4 :: Int)
  print (flatten u)
