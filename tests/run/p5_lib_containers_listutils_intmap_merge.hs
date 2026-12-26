module Main (main) where

import Data.Containers.ListUtils (nubOrd, nubOrdOn, nubInt, nubIntOn)
import Data.Graph (SCC(..), stronglyConnComp, graphFromEdges, topSort)
import qualified Data.IntMap.Lazy as IML
import qualified Data.IntMap.Merge.Lazy as IMML
import qualified Data.IntMap.Merge.Strict as IMMS
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as MS
import qualified Data.Map.Merge.Lazy as MML
import qualified Data.Sequence as Seq
import Data.Tree (Tree(..), unfoldTree, levels)

main :: IO ()
main = do
  -- Data.Containers.ListUtils
  print (nubOrd ["b", "a", "b", "c", "a", "d"])
  print (nubOrdOn (`mod` 3) [10, 11, 13, 14, 15, 16 :: Int])
  print (nubInt [5, 1, 5, 2, 1, 3, 2])
  print (nubIntOn length ["hi", "ab", "xyz", "q", "def"])

  -- Data.IntMap.Lazy + Merge.Lazy + Merge.Strict
  let m1 = IML.fromList [(1, "a"), (2, "b"), (3, "c")]
      m2 = IML.fromList [(2, "B"), (3, "C"), (4, "D")]
      mergedL = IMML.merge
        (IMML.mapMissing (\k v -> "L:" ++ show k ++ v))
        (IMML.mapMissing (\k v -> "R:" ++ show k ++ v))
        (IMML.zipWithMatched (\_ a b -> a ++ "+" ++ b))
        m1 m2
      mergedS = IMMS.merge
        IMMS.dropMissing
        (IMMS.preserveMissing)
        (IMMS.zipWithMaybeMatched (\k a b -> if k == 2 then Nothing else Just (a ++ "/" ++ b)))
        m1 m2
  print (IML.toList mergedL)
  print (IML.toList mergedS)

  -- Data.Map.Merge.Lazy mergeA (applicative/Either)
  let sm1 = MS.fromList [("x", 1 :: Int), ("y", 2)]
      sm2 = MS.fromList [("y", 20), ("z", 30)]
      resOk :: Either String (MS.Map String Int)
      resOk = MML.mergeA
        (MML.traverseMissing (\_ v -> Right (v * 10)))
        (MML.traverseMissing (\_ v -> Right (v + 1)))
        (MML.zipWithAMatched (\_ a b -> Right (a + b)))
        sm1 sm2
      resErr :: Either String (MS.Map String Int)
      resErr = MML.mergeA
        MML.preserveMissing
        MML.preserveMissing
        (MML.zipWithAMatched (\k _ _ -> Left ("conflict:" ++ k)))
        sm1 sm2
  print (fmap MS.toList resOk, resErr)

  -- IntSet, Sequence, Graph, Tree
  let s1 = IS.fromList [1, 3, 5, 7, 9]
      s2 = IS.fromList [2, 4, 6, 8]
  print (IS.disjoint s1 s2, IS.splitMember 5 s1)
  let sq = Seq.fromList [10, 20, 30, 40, 50 :: Int]
  print (Seq.lookup 2 sq, Seq.deleteAt 1 sq, Seq.insertAt 2 99 sq)
  let sccs = stronglyConnComp
        [ ("a", 1 :: Int, [2])
        , ("b", 2, [1, 3])
        , ("c", 3, [4])
        , ("d", 4, [])
        ]
  print sccs
  let (g, nodeFromV, _) = graphFromEdges [("n1", 1 :: Int, [2, 3]), ("n2", 2, [3]), ("n3", 3, [])]
  print [let (k, _, _) = nodeFromV v in k | v <- topSort g]
  let t = unfoldTree (\n -> (n, if n < 3 then [n + 1, n + 2] else [])) (1 :: Int)
  print (levels t)
