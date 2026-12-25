module Main where

import Data.Foldable (toList)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Merge.Strict as MM
import qualified Data.Map.Strict as MS
import Data.Sequence ((><))
import qualified Data.Sequence as Seq
import qualified Data.Set as Set

main :: IO ()
main = do
  let m1 = MS.fromList [("a", 1 :: Int), ("b", 2), ("c", 3)]
      m2 = MS.fromList [("b", 20 :: Int), ("c", 30), ("d", 40)]
      merged =
        MM.merge
          (MM.mapMissing (\_ x -> x * 100))
          MM.preserveMissing
          (MM.zipWithMatched (\_ x y -> x + y))
          m1
          m2
      dropped =
        MM.merge
          MM.dropMissing
          MM.dropMissing
          (MM.zipWithMatched (\_ x y -> x * y))
          m1
          m2
  print (MS.toList merged)
  print (MS.toList dropped)
  print (MS.toList (MS.alter (maybe (Just 99) (Just . (+ 10))) "a" (MS.alter (const Nothing) "b" m1)))
  print (MS.alterF (\mv -> (maybe "miss" show mv, Just (maybe 0 (+ 1) mv))) "c" m1)
  print (MS.toList (MS.unionWith (+) m1 m2), MS.toList (MS.intersectionWith (-) m2 m1))

  let im1 = IM.fromList [(1, 10 :: Int), (2, 20), (4, 40)]
      im2 = IM.fromList [(2, 200 :: Int), (3, 300), (4, 400)]
      imMerged = IM.mergeWithKey (\_ a b -> if a + b > 300 then Just (a + b) else Nothing) (IM.map negate) id im1 im2
  print (IM.toList imMerged)
  print (IM.updateLookupWithKey (\k v -> Just (k + v)) 2 im1)
  print (IM.splitLookup 2 im1)

  let s1 = Seq.fromList [5, 1, 4, 2, 3 :: Int]
      s2 = Seq.fromList [10, 20, 30 :: Int]
      combined = Seq.sort s1 >< s2
  print (toList combined)
  let (p1, p2) = Seq.splitAt 4 combined
  print (toList p1, toList p2)
  print (let (a, b) = Seq.spanl (< 4) combined in (toList a, toList b))
  print (let (a, b) = Seq.breakr (< 10) combined in (toList a, toList b))
  print (map toList (toList (Seq.chunksOf 3 combined)))

  let setA = Set.fromList [1, 3, 5, 7 :: Int]
      setB = Set.fromList [2, 4, 6 :: Int]
  print (Set.disjoint setA setB, Set.isSubsetOf (Set.fromList [1, 5]) setA)
  print (Set.lookupLT 5 setA, Set.lookupGE 4 setA, Set.lookupGE 8 setA)
  print (Set.toList (Set.cartesianProduct (Set.fromList [1, 2 :: Int]) (Set.fromList ['x', 'y'])))
