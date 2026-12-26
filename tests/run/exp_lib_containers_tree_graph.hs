module Main where
import Data.Graph
import Data.Tree

main :: IO ()
main = do
  let t = unfoldTree (\n -> (n, if n >= 3 then [] else [n + 1, n + 2])) (1 :: Int)
  print (flatten t)
  print (levels t)

  let g = buildG (1, 5) [(1, 2), (2, 3), (3, 1), (3, 4), (4, 5)]
      sccs = stronglyConnComp
        [ ("a", 1 :: Int, [2])
        , ("b", 2, [3])
        , ("c", 3, [1, 4])
        , ("d", 4, [5])
        , ("e", 5, [])
        ]
  print (reachable g 1)
  print (map flattenSCC sccs)
