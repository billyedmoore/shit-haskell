module Main where

import Data.Foldable (toList)
import qualified Data.Graph as G
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as M
import Data.Sequence ((<|), (|>), (><), Seq)
import qualified Data.Sequence as Seq
import qualified Data.Set as S
import qualified Data.Tree as T

-- Covers Data.Map.Strict, Data.IntMap.Strict, Data.Set, Data.IntSet,
-- Data.Sequence, Data.Tree, and Data.Graph (SCC, topSort, reachable).

main :: IO ()
main = do
  -- Map.Strict: mergeWithKey, splitLookup, lookupGE, alterF
  let m1 = M.fromList [("a", 1 :: Int), ("b", 2), ("d", 4)]
      m2 = M.fromList [("b", 20), ("c", 30), ("d", 40)]
      merged = M.mergeWithKey (\_ x y -> Just (x + y)) id (M.map negate) m1 m2
      (lt, mv, gt) = M.splitLookup "c" merged
  print (M.toList merged)
  print (M.toList lt, mv, M.toList gt, M.lookupGE "b" m1)

  -- IntMap & IntSet & Set
  let im1 = IM.fromList [(1, 10 :: Int), (2, 20), (3, 30)]
      im2 = IM.fromList [(2, 200), (4, 400)]
  print (IM.toList (IM.unionWith (+) im1 im2), IM.toList (IM.intersectionWith (*) im1 im2))
  let s1 = S.fromList [1, 2, 3 :: Int]
      s2 = S.fromList [3, 4 :: Int]
  print (S.size (S.powerSet s1), S.toList (S.cartesianProduct s1 s2))
  let is1 = IS.fromList [2, 4, 6, 8]
      (ilo, found, ihi) = IS.splitMember 4 is1
  print (IS.toList ilo, found, IS.toList ihi)

  -- Sequence
  let sq :: Seq Int
      sq = (1 <| (Seq.fromList [2, 3] >< Seq.fromList [4, 5])) |> 6
      sq2 = Seq.adjust' (* 10) 2 (Seq.update 4 50 sq)
  print (toList sq2, map toList (toList (Seq.chunksOf 2 sq)))

  -- Tree
  let tr = T.unfoldTree (\n -> (n, if n < 4 then [2 * n, 2 * n + 1] else [])) (1 :: Int)
  print (T.levels tr, T.flatten tr, T.foldTree (\x cs -> x + sum cs) tr)

  -- Graph: stronglyConnComp, topSort, reachable
  let edges =
        [ ("A", "A", ["B"])
        , ("B", "B", ["C", "D"])
        , ("C", "C", ["A"])
        , ("D", "D", ["E"])
        , ("E", "E", [])
        ]
      sccs = G.stronglyConnComp edges
      (g, nodeFromV, vFromKey) = G.graphFromEdges edges
      reachB = case vFromKey "B" of
        Just v  -> map (\u -> let (k, _, _) = nodeFromV u in k) (G.reachable g v)
        Nothing -> []
  print sccs
  print (length (G.topSort g), reachB)
