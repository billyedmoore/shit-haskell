module Main where
import Data.Graph
import Data.Tree (flatten)

main :: IO ()
main = do
  let g = buildG (1, 6) [(1, 2), (2, 3), (3, 1), (3, 4), (4, 5), (5, 4), (4, 6)]
  print (vertices g, edges g)
  print (topSort (buildG (1, 4) [(1, 2), (1, 3), (2, 4), (3, 4)]))
  print (path g 1 6, path g 6 1)
  print (reachable g 4)
  print (map flatten (scc g))
  let sccs = stronglyConnComp
        [ ("a", 1 :: Int, [2])
        , ("b", 2, [3])
        , ("c", 3, [1, 4])
        , ("d", 4, [])
        ]
  print sccs
