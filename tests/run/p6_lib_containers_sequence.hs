module Main where
import Data.Foldable (toList)
import Data.Sequence (Seq(..), (<|), (|>), (><))
import qualified Data.Sequence as Seq

main :: IO ()
main = do
  let s0 = Seq.fromList [1..8 :: Int]
      s1 = (0 <| s0) |> 9
  print (Seq.length s1, Seq.lookup 5 s1, Seq.lookup 99 s1)
  print (toList (Seq.update 2 99 s0))
  print (toList (Seq.adjust' (* 10) 3 s0))
  print (let (l, r) = Seq.splitAt 4 s0 in (toList l, toList r, toList (r >< l)))
  print (toList (Seq.reverse s0), toList (Seq.sort (Seq.fromList [5, 1, 4, 1, 3, 2 :: Int])))
  print (case s1 of a :<| (rest :|> z) -> (a, Seq.length rest, z); _ -> (-1, -1, -1))
  print (Seq.elemIndexL 4 s0, Seq.findIndexR even s0)
