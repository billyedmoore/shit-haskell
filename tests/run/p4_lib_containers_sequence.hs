module Main where

import Data.Foldable (toList)
import qualified Data.Sequence as S
import Data.Sequence ((<|), (|>), (><), ViewL(..), ViewR(..))

main :: IO ()
main = do
  let s0 = 1 <| (S.fromList [2, 3, 4 :: Int] |> 5)
      s1 = s0 >< S.fromList [9, 7, 8, 6]
      s2 = S.adjust' (* 10) 2 s1
      (a, b) = S.splitAt 4 s2
      vl = case S.viewl a of { x :< xs -> (x, toList xs); EmptyL -> (-1, []) }
      vr = case S.viewr b of { xs :> x -> (toList xs, x); EmptyR -> ([], -1) }
  print (vl, vr, S.lookup 3 s2, S.lookup 99 s2, toList (S.sort s1))
