module Main where
import qualified Data.Set as S

main :: IO ()
main = do
  let s1 = S.fromList [1, 3, 5, 7, 9 :: Int]
      s2 = S.fromList [2, 3, 5, 8 :: Int]
  print (S.toList (S.union s1 s2))
  print (S.toList (S.intersection s1 s2))
  print (S.toList (S.difference s1 s2))
  print (S.isSubsetOf (S.fromList [3, 5]) s1, S.disjoint (S.fromList [2, 8]) s1)
  print (S.lookupLT 5 s1, S.lookupGE 5 s1, S.splitMember 5 s1)
  print (S.toList (S.powerSet (S.fromList [1, 2, 3 :: Int])))
  print (S.toList (S.cartesianProduct (S.fromList [1, 2 :: Int]) (S.fromList ['a', 'b'])))
