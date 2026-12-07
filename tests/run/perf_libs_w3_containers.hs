module Main where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Sequence as Seq
import Data.Sequence (ViewL(..), ViewR(..), (<|), (|>), (><))
import Data.Foldable (toList, foldMap)
import Data.Monoid (Sum(..))

main :: IO ()
main = do
  let im = IM.fromList [(i, i * 10) | i <- [1..50]]
  print (IM.member 25 im, IM.notMember 99 im, IM.lookup 13 im, IM.findWithDefault (-1) 99 im, im IM.! 7)

  let is0 = IS.fromList [2, 4 .. 100]
      is1 = IS.insert 55 (IS.delete 40 is0)
  print (IS.size is1, IS.member 55 is1, IS.member 40 is1, IS.notMember 41 is1)

  let m = M.fromList [("k" ++ show i, i) | i <- [1..40]]
  print (M.member "k12" m, M.lookup "k33" m, M.findWithDefault 0 "missing" m)

  let s = S.fromList [1..40 :: Int]
  print (S.member 17 s, S.notMember 41 s, S.size s)

  let sq0 = foldl (|>) Seq.empty [1..30 :: Int]
      sq1 = foldr (<|) Seq.empty [100..115 :: Int]
      sq2 = sq1 >< sq0
  print (Seq.null Seq.empty, Seq.null sq2, Seq.length sq2)
  print (getSum (foldMap Sum sq2))
  case Seq.viewl sq2 of
    EmptyL -> putStrLn "emptyL"
    x :< xs -> print (x, Seq.length xs, take 5 (toList xs))
  case Seq.viewr sq2 of
    EmptyR -> putStrLn "emptyR"
    xs :> x -> print (x, Seq.length xs, take 5 (reverse (toList xs)))
  print (Seq.viewl (Seq.empty :: Seq.Seq Int), Seq.viewr (Seq.empty :: Seq.Seq Int))
  print (Seq.viewl (Seq.singleton (42 :: Int)), Seq.viewr (Seq.singleton (42 :: Int)))
