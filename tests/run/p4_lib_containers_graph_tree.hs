module Main where

import qualified Data.Graph as G
import qualified Data.Tree as T

main :: IO ()
main = do
  let tr = T.unfoldTree (\n -> (n, if n < 3 then [n + 1, n + 2] else [])) (1 :: Int)
      sccs = G.stronglyConnComp
        [ ("a", 1 :: Int, [2])
        , ("b", 2, [1, 3])
        , ("c", 3, [4])
        , ("d", 4, [])
        ]
      (g, _, _) = G.graphFromEdges
        [ ("a", 1 :: Int, [2])
        , ("b", 2, [3])
        , ("c", 3, [4])
        , ("d", 4, [])
        ]
  print (T.flatten tr, T.levels tr, map G.flattenSCC sccs, G.topSort g, G.path g 0 3, G.path g 3 0)
