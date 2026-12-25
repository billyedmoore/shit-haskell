module Main where

import qualified Data.Graph as G
import qualified Data.IntSet as IS
import qualified Data.Tree as T

main :: IO ()
main = do
  -- Data.Tree: unfoldTree, foldTree, levels, flatten
  let tree = T.unfoldTree (\n -> (n, if n < 4 then [n * 2, n * 2 + 1] else [])) (1 :: Int)
      treeSum = T.foldTree (\x cs -> x + sum cs) tree
      treeDepth = T.foldTree (\_ cs -> 1 + if null cs then (0 :: Int) else maximum cs) tree
  print (T.flatten tree)
  print (T.levels tree)
  print (treeSum, treeDepth)

  -- Data.Graph: stronglyConnComp, graphFromEdges, topSort, reachable
  let sccs = G.stronglyConnComp
        [ ("a", 1 :: Int, [2])
        , ("b", 2, [3])
        , ("c", 3, [1, 4])
        , ("d", 4, [5])
        , ("e", 5, [])
        ]
      showScc (G.AcyclicSCC x) = "A:" ++ x
      showScc (G.CyclicSCC xs) = "C:" ++ show xs
  print (map showScc sccs)

  let (g, nodeFromV, vFromKey) = G.graphFromEdges
        [ ("n0", 0 :: Int, [1, 2])
        , ("n1", 1, [3])
        , ("n2", 2, [3, 4])
        , ("n3", 3, [4])
        , ("n4", 4, [])
        ]
      lbl v = let (name, _, _) = nodeFromV v in name
  print (map lbl (G.topSort g))
  case vFromKey 0 of
    Just v0 -> print (map lbl (G.reachable g v0))
    Nothing -> putStrLn "missing"

  -- Data.IntSet
  let s1 = IS.fromList [1, 3, 5, 7, 9, 11]
      s2 = IS.fromList [2, 3, 5, 8, 11, 13]
  print (IS.toList (IS.union s1 s2))
  print (IS.toList (IS.intersection s1 s2))
  print (IS.toList (IS.difference s1 s2))
  print (IS.toList (IS.filter (> 5) s1), IS.member 7 s1, IS.size s1, IS.findMin s1, IS.findMax s1)
