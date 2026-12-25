module Main where

import Ops (scaleList, sumScores)
import Types (Metric (..), Score (..))

main :: IO ()
main = do
  let ms = [Metric 3 "ab", Metric 10 "hello", Metric 0 ""]
  print (map score ms)
  print (sumScores ms)
  print (scaleList 3 (scaleList 5 [1, 2, 3, 4]))
