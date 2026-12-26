module Main where

import qualified Data.Map.Strict as M
import qualified Data.IntMap.Strict as IM
import qualified Data.Set as S
import qualified Data.IntSet as IS
import qualified Data.Sequence as Seq
import Data.Sequence ((<|), (|>), (><), ViewL(..), ViewR(..))
import qualified Data.Graph as G

main :: IO ()
main = do
  let m1 = M.fromList [("a", 1 :: Int), ("b", 2), ("c", 3)]
      m2 = M.fromList [("b", 20), ("c", 30), ("d", 40)]
  print (M.toList (M.unionWith (+) m1 m2))
  print (M.toList (M.intersectionWith (*) m1 m2))
  print (M.toList (M.difference m1 m2))
  print (M.splitLookup "b" m1)
  print (M.alter (maybe (Just 99) (\v -> Just (v + 1))) "a" (M.alter (const Nothing) "c" m1))
  let im = IM.fromList [(1, "x"), (5, "y"), (3, "z")]
  print (IM.toAscList im, IM.lookupLT 4 im, IM.lookupGT 3 im)
  let is1 = IS.fromList [1, 3, 5, 7, 9]
      is2 = IS.fromList [2, 3, 5, 8]
  print (IS.toList (IS.union is1 is2), IS.toList (IS.intersection is1 is2), IS.disjoint is1 (IS.fromList [2, 4]))
  let s1 = S.fromList [1, 2, 3 :: Int]
  print (S.size (S.powerSet s1), S.toList (S.cartesianProduct (S.fromList [1, 2 :: Int]) (S.fromList ['a', 'b'])))
  let sq = (0 <| Seq.fromList [1, 2, 3 :: Int]) |> 4
      sq2 = sq >< Seq.fromList [5, 6]
  print (Seq.viewl sq2, Seq.viewr sq2)
  print (Seq.adjust' (* 10) 2 sq2, Seq.splitAt 3 sq2, Seq.sort (Seq.fromList [5, 1, 4, 2, 3 :: Int]))
  let sccs = G.stronglyConnComp [("a", 1 :: Int, [2]), ("b", 2, [3]), ("c", 3, [2, 4]), ("d", 4, [])]
  print sccs
  let g = G.buildG (1, 4) [(1, 2), (2, 3), (1, 4), (4, 3)]
  print (G.topSort g, G.reachable g 1, G.reachable g 4)
