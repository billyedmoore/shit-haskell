module Main where
import qualified Data.IntSet as IS
import Data.Sequence (Seq, (<|), (|>), (><))
import qualified Data.Sequence as Seq
import qualified Data.Set as S

main :: IO ()
main = do
  let s1 = S.fromList [1, 3, 5, 7 :: Int]
      s2 = S.fromList [3, 4, 5, 6 :: Int]
  print (S.toList (S.union s1 s2), S.toList (S.intersection s1 s2), S.toList (S.difference s1 s2))

  let is1 = IS.fromList [10, 20, 30, 40]
      is2 = IS.delete 20 (IS.insert 25 is1)
  print (IS.toList is2, IS.member 25 is2, IS.lookupLT 30 is2)

  let q0 = Seq.fromList [2, 3, 4 :: Int]
      q1 = (1 <| q0) |> 5
      q2 = Seq.adjust' (* 10) 2 (q1 >< Seq.singleton 6)
      (ql, qr) = Seq.splitAt 3 q2
  print (ql, qr, Seq.viewl q2, Seq.viewr q2)
